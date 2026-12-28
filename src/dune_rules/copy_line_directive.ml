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

  let stamp () =
    match Stat.stat (Path.to_string file) with
    | stat -> Some (stat.ctime, stat.ino)
    | exception Unix.Unix_error _ -> None
  ;;

  let save_snapshot origins =
    try
      Persistent.dump file origins;
      stamp ()
    with
    | (Sys_error _ | Unix.Unix_error _) as exn ->
      Log.warn
        "Failed to write Merlin copy database"
        [ "error", Dyn.string (Printexc.to_string exn) ];
      None
  ;;

  let load_destinations () =
    match load () with
    | None -> Path.Build.Map.empty
    | Some table ->
      Path.Build.Table.foldi table ~init:Path.Build.Map.empty ~f:(fun dst src acc ->
        Path.Build.Map.add_multi acc src dst)
      |> Path.Build.Map.map ~f:(List.sort ~compare:Path.Build.compare)
  ;;

  (* Capture the version of each intermediate at the time of the read.
     Only the last write to a produced file can escape the action. *)
  type write =
    | Other
    | From of Path.Build.t * write option

  let overlay_contains ~staged writes path =
    let exists () = Result.is_ok (Path.Untracked.stat path) in
    match path, staged with
    | In_build_dir file, _ when Path.Build.Map.mem writes file -> true
    | In_build_dir _, Some staged ->
      (* A staged directory includes descendants not listed individually. *)
      let staged = Lazy.force staged in
      let rec under_staged_directory path =
        match Path.parent path with
        | None -> false
        | Some dir -> Path.Set.mem staged dir || under_staged_directory dir
      in
      Path.Set.mem staged path || (under_staged_directory path && exists ())
    | _ -> exists ()
  ;;

  let writes ~staged targets action =
    let check_output = ref false in
    let other acc dst =
      if Path.Build.Map.mem acc dst then check_output := true;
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
      | Copy (src, dst) when Targets.Produced.mem_dir targets dst ->
        (* A recursive copy overlays only the children present in [src].
           Their bytes may be identical to the earlier copy#. *)
        let prefix = Path.build dst in
        Path.Build.Map.mapi acc ~f:(fun path write ->
          match write with
          | Other -> Other
          | From _ ->
            (match Path.drop_prefix (Path.build path) ~prefix with
             | Some rel when overlay_contains ~staged acc (Path.append_local src rel) ->
               Other
             | _ -> write))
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

  let compound ~staged targets action =
    let writes, check_output = writes ~staged targets action in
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
    Path.Build.Map.filter_mapi writes ~f:resolve
  ;;

  let rec sources ~staged (action : Action.t) targets =
    match action with
    | Chdir (_, action)
    | Setenv (_, _, action)
    | Setenv_path (_, _, action)
    | With_accepted_exit_codes (_, action)
    | Redirect_in (_, _, action)
    | Ignore (_, action) -> sources ~staged action targets
    | Extension _ ->
      (match A.of_action action with
       | Some { src = In_build_dir src; dst; merlin = true }
         when Targets.Produced.mem targets dst -> Path.Build.Map.singleton dst src
       | _ -> Path.Build.Map.empty)
    | Progn _ | Pipe _ | Concurrent _ | Redirect_out _ | Redirect_out_atomic _ ->
      compound ~staged targets action
    | _ -> Path.Build.Map.empty
  ;;

  type publication =
    | Uninitialized
    | Dirty
    | Cached of (Time.t * int) option

  let observe_outputs ~generation cached : Build_config.output_observer =
    (* The editor reads a snapshot. Never import it over a populated workspace
       cache, even if it was replaced while Dune was running. *)
    let origins, initial =
      match cached with
      | Some (origins, stamp) -> origins, Cached stamp
      | None ->
        (match load () with
         | None -> Path.Build.Table.create 16, Uninitialized
         | Some table -> table, Dirty)
    in
    let state = ref initial in
    let last_generation = ref generation in
    let refreshed = Path.Build.Table.create 16 in
    let remove dst =
      if Path.Build.Table.mem origins dst
      then (
        state := Dirty;
        Path.Build.Table.remove origins dst)
    in
    let produced ~generation ~staged action targets =
      let current = sources ~staged action targets in
      (* A cache hit can reuse another rule's byte-identical output. *)
      if Path.Build.Table.length origins > 0
      then
        Targets.Produced.iter_files targets ~f:(fun rel _ ->
          let dst = Path.Build.append_local targets.root rel in
          if not (Path.Build.Map.mem current dst) then remove dst);
      Path.Build.Map.iteri current ~f:(fun dst src ->
        if generation <> !last_generation
        then Path.Build.Table.set refreshed dst generation;
        match Path.Build.Table.find origins dst with
        | Some old when Path.Build.equal old src -> ()
        | _ ->
          state := Dirty;
          Path.Build.Table.set origins dst src)
    in
    let publish ~generation ~valid =
      (* Batch directory removals. A path recreated since the last publication
         must be checked against the generation when it was rebuilt. *)
      if generation <> !last_generation
      then (
        Path.Build.Table.filteri_inplace origins ~f:(fun ~key:path ~data:_ ->
          let generation =
            Option.value (Path.Build.Table.find refreshed path) ~default:!last_generation
          in
          let keep = valid path ~generation in
          if not keep then state := Dirty;
          keep);
        Path.Build.Table.clear refreshed;
        last_generation := generation);
      let record stamp =
        match !state, stamp with
        | Cached None, None -> None
        | _ ->
          state := Cached stamp;
          Some (origins, stamp)
      in
      match !state with
      (* An unrelated build cannot establish that a missing index was empty. *)
      | Uninitialized -> None
      | (Dirty | Cached _) as state ->
        (match state, stamp () with
         | _, None when Path.Build.Table.length origins = 0 -> record None
         | Cached (Some (time, ino)), Some (now, current)
           when Time.compare time now = Eq && ino = current -> None
         (* A failed write leaves no stamp, so the next request retries. *)
         | _ -> record (save_snapshot origins))
    in
    { remove; produced; publish }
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
