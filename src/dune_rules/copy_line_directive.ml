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
    { copy : (Path.Build.t * write option) option
    ; mutable visible : bool
    }

  let writes action =
    let has_copy = ref false in
    let check_output = ref false in
    let rec collect acc (action : Action.t) =
      let write dst copy = Path.Build.Map.set acc dst { copy; visible = false } in
      match action with
      | Extension _ ->
        (match A.of_action action with
         | Some { src = In_build_dir src; dst; merlin = true } ->
           has_copy := true;
           write dst (Some (src, Path.Build.Map.find acc src))
         | Some { dst; _ } -> write dst None
         | None ->
           check_output := true;
           acc)
      | Copy (_, dst)
      | Symlink (_, dst)
      | Hardlink (_, dst)
      | Write_file (dst, _, _)
      | Rename (_, dst) -> write dst None
      | Redirect_out (_, dst, _, action) ->
        check_output := true;
        collect (write dst None) action
      | Redirect_out_atomic (dst, action) ->
        Path.Build.Map.set (collect acc action) dst { copy = None; visible = false }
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
    (if !has_copy then writes else Path.Build.Map.empty), !check_output
  ;;

  (* A command or a redirected channel can overwrite a copy. Check the
     whole chain of directives in the final output, including those of
     intermediates no longer present in the sandbox. *)
  let has_directives dst write =
    let rec loop ic { copy; _ } =
      match copy with
      | None -> true
      | Some (src, previous) ->
        let expected = line_directive (Path.build src) in
        if not (String.equal expected (really_input_string ic (String.length expected)))
        then false
        else (
          match previous with
          | None -> true
          | Some w -> loop ic w)
    in
    try Io.with_file_in_exn (Path.build dst) ~f:(fun ic -> loop ic write) with
    | End_of_file | Sys_error _ | Unix.Unix_error _ -> false
  ;;

  let compound targets action =
    let writes, check_output = writes action in
    Path.Build.Map.iteri writes ~f:(fun dst w ->
      w.visible
      <- Targets.Produced.mem targets dst
         && ((not check_output) || Option.is_none w.copy || has_directives dst w));
    (* Keep an edge to a surviving declared target. Otherwise chase
       the version that was read, not a subsequent write to that path. *)
    let rec source { copy; _ } =
      match copy with
      | None -> None
      | Some (src, None) -> if Path.Build.Map.mem writes src then None else Some src
      | Some (src, Some previous) ->
        if previous.visible then Some src else source previous
    in
    Path.Build.Map.foldi writes ~init:Path.Build.Set.empty ~f:(fun dst w acc ->
      if not w.visible
      then acc
      else (
        match source w with
        | None -> acc
        | Some src ->
          set ~dst ~src:(Some src);
          Path.Build.Set.add acc dst))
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

  let () = At_exit.at_exit_ignore Dune_trace.at_exit dump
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
