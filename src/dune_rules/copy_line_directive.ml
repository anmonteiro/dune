open Import

let line_directive src =
  let fn = Path.drop_optional_build_context_maybe_sandboxed src |> Path.to_string in
  let directive = if Foreign_language.has_foreign_extension ~fn then "line" else "" in
  sprintf "#%s 1 %S\n" directive fn
;;

module Spec = struct
  type ('path, 'target) t =
    { src : 'path
    ; dst : 'target
    ; merlin : bool
    }

  let name = "copy-line-directive"
  let version = 4
  let runs_process = false
  let can_run_in_action_runner = false
  let bimap { src; dst; merlin } f g = { src = f src; dst = g dst; merlin }
  let is_useful_to_memoize = true

  let encode { src; dst; merlin } path target : Sexp.t =
    List [ path src; target dst; Atom (Bool.to_string merlin) ]
  ;;

  let action { src; dst; merlin = _ } ~ectx:_ ~eenv:_ =
    Io.with_file_in_exn src ~f:(fun ic ->
      Io.with_file_out (Path.build dst) ~f:(fun oc ->
        output_string oc (line_directive src);
        Io.copy_channels ic oc));
    Fiber.return ()
  ;;
end

module A = Action_ext.Make (Spec)

module DB = struct
  module Persistent = Dune_util.Persistent.Make (struct
      type nonrec t = Path.Build.t Path.Build.Table.t

      let name = "COPY-LINE-DIRECTIVE-MAP"
      let sharing = true
      let version = 5
      let repr = Repr.abstract (Path.Build.Table.to_dyn Path.Build.to_dyn)
    end)

  let file = Path.relative Path.build_dir ".copy-db"

  let load () =
    try Persistent.load file with
    | (Sys_error _ | Unix.Unix_error _ | End_of_file) as exn ->
      Log.warn
        "Failed to read Merlin copy database"
        [ "error", Dyn.string (Printexc.to_string exn) ];
      None
  ;;

  let needs_dumping = ref false

  (* Only the build process keeps the table between rules. *)
  let t =
    lazy
      (match load () with
       | None -> Path.Build.Table.create 128
       | Some t -> t)
  ;;

  let dump () =
    if !needs_dumping && Path.build_dir_exists ()
    then (
      try
        Persistent.dump file (Lazy.force t);
        needs_dumping := false
      with
      | (Sys_error _ | Unix.Unix_error _) as exn ->
        Log.warn
          "Failed to write Merlin copy database"
          [ "error", Dyn.string (Printexc.to_string exn) ])
  ;;

  let load_destinations () =
    match load () with
    | None -> Path.Build.Map.empty
    | Some table ->
      Path.Build.Table.foldi table ~init:Path.Build.Map.empty ~f:(fun dst src acc ->
        Path.Build.Map.add_multi acc src dst)
      |> Path.Build.Map.map ~f:(List.sort ~compare:Path.Build.compare)
  ;;

  let set ~dst ~src =
    let table = Lazy.force t in
    if not (Option.equal Path.Build.equal src (Path.Build.Table.find table dst))
    then (
      needs_dumping := true;
      match src with
      | None -> Path.Build.Table.remove table dst
      | Some src -> Path.Build.Table.set table dst src)
  ;;

  (* Capture the version of each intermediate at the time of the read.
     Only the last write to a produced file can escape the action. *)
  type write =
    | Other
    | From of Path.Build.t * write option

  let writes action =
    let check_output = ref false in
    let other acc dst =
      check_output := true;
      Path.Build.Map.set acc dst Other
    in
    let rec collect acc (action : Action.t) =
      match action with
      | Extension _ ->
        (match A.of_action action with
         | Some { src = In_build_dir src; dst; merlin = true } ->
           Path.Build.Map.set acc dst (From (src, Path.Build.Map.find acc src))
         | Some { dst; _ } -> other acc dst
         | None ->
           check_output := true;
           acc)
      (* A directory copy can also overwrite children of [dst]. *)
      | Copy (_, dst)
      | Symlink (_, dst)
      | Hardlink (_, dst)
      | Write_file (dst, _, _)
      | Rename (_, dst) -> other acc dst
      | Redirect_out (_, dst, _, action) ->
        (* The channel opens lazily, possibly after a nested copy read [dst]. *)
        check_output := true;
        let acc =
          if Path.Build.Map.mem acc dst then acc else Path.Build.Map.set acc dst Other
        in
        collect acc action
      | Redirect_out_atomic (dst, action) -> other (collect acc action) dst
      | Chdir (_, action)
      | Setenv (_, _, action)
      | Setenv_path (_, _, action)
      | With_accepted_exit_codes (_, action)
      | Redirect_in (_, _, action)
      | Ignore (_, action) -> collect acc action
      | Progn actions -> List.fold_left actions ~init:acc ~f:collect
      | Pipe (_, actions) | Concurrent actions ->
        check_output := true;
        List.fold_left actions ~init:acc ~f:collect
      | Run _ | System _ | Bash _ | If_file_exists _ ->
        check_output := true;
        acc
      | Echo _ | Cat _ | Remove_tree _ | Mkdir _ | Diff _ -> acc
    in
    let writes = collect Path.Build.Map.empty action in
    writes, !check_output
  ;;

  (* Compare the bytes after the directive with the final intermediate.
     On mismatch, resume at its old directive in the consumer instead. *)
  let same_input src ic =
    let pos = pos_in ic in
    let same =
      Io.with_file_in_exn (Path.build src) ~f:(fun input ->
        let rec loop remaining =
          remaining = 0
          ||
          let n = Int.min remaining 65536 in
          String.equal (really_input_string ic n) (really_input_string input n)
          && loop (remaining - n)
        in
        let len = in_channel_length input in
        len = in_channel_length ic - pos && loop len)
    in
    if not same then seek_in ic pos;
    same
  ;;

  let compound targets action =
    let writes, check_output = writes action in
    (* Only link to an input of the rule or to the version of a produced
       intermediate that was actually read. Temporaries must be followed. *)
    let still_current src previous ic =
      let last = Path.Build.Map.find writes src in
      Option.equal phys_equal previous last
      &&
      if Targets.Produced.mem targets src
      then Option.forall ic ~f:(same_input src)
      else Option.is_none last
    in
    let rec source ic = function
      | Other -> None
      | From (src, previous) ->
        let matches ic =
          let expected = line_directive (Path.build src) in
          String.equal expected (really_input_string ic (String.length expected))
        in
        if not (Option.forall ic ~f:matches)
        then None
        else if still_current src previous ic
        then Some src
        else Option.bind previous ~f:(source ic)
    in
    let resolve dst = function
      | Other -> None
      | From _ when not (Targets.Produced.mem targets dst) -> None
      | From _ as w when not check_output -> source None w
      | From _ as w ->
        (try Io.with_file_in_exn (Path.build dst) ~f:(fun ic -> source (Some ic) w) with
         | End_of_file | Sys_error _ | Unix.Unix_error _ -> None)
    in
    Path.Build.Map.foldi writes ~init:Path.Build.Set.empty ~f:(fun dst w acc ->
      match resolve dst w with
      | None -> acc
      | Some src ->
        set ~dst ~src:(Some src);
        Path.Build.Set.add acc dst)
  ;;

  let rec produced (action : Action.t) targets =
    match action with
    | Chdir (_, action)
    | Setenv (_, _, action)
    | Setenv_path (_, _, action)
    | With_accepted_exit_codes (_, action)
    | Redirect_in (_, _, action)
    | Ignore (_, action) -> produced action targets
    | Extension _ ->
      (match A.of_action action with
       | Some { src = In_build_dir src; dst; merlin = true }
         when Targets.Produced.mem targets dst ->
         set ~dst ~src:(Some src);
         Path.Build.Set.singleton dst
       | _ -> Path.Build.Set.empty)
    | Progn _ | Pipe _ | Concurrent _ | Redirect_out _ | Redirect_out_atomic _ ->
      compound targets action
    | _ -> Path.Build.Set.empty
  ;;

  let artifacts : Dune_engine.Build_config.artifact_index =
    { initial = (fun () -> Path.Build.Table.keys (Lazy.force t))
    ; produced
    ; forget = (fun dst -> set ~dst ~src:None)
    ; flush = dump
    }
  ;;
end

let action (context : Context.t) ~src ~dst =
  A.action { src; dst; merlin = Context.merlin context } |> Action.Full.make
;;

let builder context ~src ~dst =
  let open Action_builder.O in
  Action_builder.with_file_targets
    ~file_targets:[ dst ]
    (Action_builder.path src >>> Action_builder.return (action context ~src ~dst))
;;
