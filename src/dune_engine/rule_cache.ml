open Import
open Dune_cache.Hit_or_miss

let artifacts = lazy (Build_config.get ()).artifacts

(* Stores information for deciding if a rule needs to be re-executed. *)
module Database = struct
  let get path =
    let t = Workspace_cache.rule_cache () in
    Path.Build.Table.find t.rules path
  ;;

  let set path e (targets : _ Targets.Produced.t) =
    let t = Workspace_cache.rule_cache () in
    Workspace_cache.mark_dirty ();
    Path.Build.Table.set t.rules path e;
    let set_digest p digest =
      let digest =
        { Workspace_cache.Rule_cache.digest
        ; siblings = targets
        ; generation = t.generation
        }
      in
      Path.Build.Table.set t.digests (Path.Build.append_local targets.root p) digest
    in
    Targets.Produced.iteri targets ~f:set_digest ~d:(fun _ -> ())
  ;;

  (* The workspace cache and the auxiliary index can be lost independently. *)
  let indexed (t : Workspace_cache.Rule_cache.t) =
    match t.indexed with
    | Some paths -> paths
    | None ->
      let paths = Path.Build.Table.create 16 in
      List.iter ((Lazy.force artifacts).initial ()) ~f:(fun path ->
        Path.Build.Table.set paths path t.generation);
      t.indexed <- Some paths;
      paths
  ;;

  let forget indexed path =
    if Path.Build.Table.mem indexed path
    then (
      Workspace_cache.mark_dirty ();
      Path.Build.Table.remove indexed path;
      (Lazy.force artifacts).forget path)
  ;;

  let remove (targets : Targets.Validated.t) =
    let t = Workspace_cache.rule_cache () in
    Workspace_cache.mark_dirty ();
    let indexed = indexed t in
    let remove path =
      forget indexed path;
      Fs_memo.Source_file_copy_cache.remove path;
      Path.Build.Table.remove t.digests path
    in
    Targets.Validated.iter targets ~file:remove ~dir:remove
  ;;

  let remove_target path =
    Fs_memo.Source_file_copy_cache.remove path;
    let t = Workspace_cache.rule_cache () in
    Workspace_cache.mark_dirty ();
    forget (indexed t) path;
    match Path.Build.Table.find t.digests path with
    | None -> ()
    | Some { digest = _; siblings; generation } ->
      let head = Targets.Produced.head siblings in
      let is_same_entry (entry : Workspace_cache.Rule_cache.digest) =
        phys_equal entry.siblings siblings && entry.generation = generation
      in
      let head_still_matches =
        Workspace_cache.Rule_cache.is_generation_valid t head ~generation
        &&
        match Path.Build.Table.find t.digests head with
        | Some entry -> is_same_entry entry
        | None ->
          Path.Build.Table.mem t.rules head
          && not
               (Targets.Produced.all_files_seq siblings
                |> Seq.exists (fun (rel, _) ->
                  let p = Path.Build.append_local siblings.root rel in
                  match Path.Build.Table.find t.digests p with
                  | Some entry -> not (is_same_entry entry)
                  | None -> false))
      in
      if head_still_matches then Path.Build.Table.remove t.rules head;
      Targets.Produced.iter_files siblings ~f:(fun rel (_ : Digest.t) ->
        let p = Path.Build.append_local siblings.root rel in
        match Path.Build.Table.find t.digests p with
        | Some entry when is_same_entry entry -> Path.Build.Table.remove t.digests p
        | None | Some _ -> ())
  ;;

  let digest path =
    let t = Workspace_cache.rule_cache () in
    match Path.Build.Table.find t.digests path with
    | None -> None
    | Some ({ generation; _ } as digest) ->
      if Workspace_cache.Rule_cache.is_generation_valid t path ~generation
      then Some digest
      else (
        remove_target path;
        None)
  ;;

  let pending_invalidations = ref false

  let remove_subtree root =
    Fs_memo.Source_file_copy_cache.remove_subtree root;
    let t = Workspace_cache.rule_cache () in
    Workspace_cache.mark_dirty ();
    if Path.Build.Table.length (indexed t) > 0 then pending_invalidations := true;
    t.generation <- t.generation + 1;
    Path.Build.Table.set t.invalidated_subtrees root t.generation
  ;;

  (* Check all removed subtrees in one pass. Files produced again before
     publication have a new generation, even if the bytes are identical. *)
  let forget_invalidated () =
    if !pending_invalidations
    then (
      pending_invalidations := false;
      let t = Workspace_cache.rule_cache () in
      Path.Build.Table.filteri_inplace (indexed t) ~f:(fun ~key:path ~data:generation ->
        let valid = Workspace_cache.Rule_cache.is_generation_valid t path ~generation in
        if not valid then (Lazy.force artifacts).forget path;
        valid))
  ;;
end

let flush_artifacts () =
  Database.forget_invalidated ();
  if Lazy.is_val artifacts then (Lazy.force artifacts).flush ()
;;

let () = At_exit.at_exit_ignore Workspace_cache.at_exit flush_artifacts

let observe ~action targets =
  let t = Workspace_cache.rule_cache () in
  let indexed = Database.indexed t in
  let current = (Lazy.force artifacts).produced action targets in
  (* A cache hit can reuse another rule's byte-identical output without
     removing it first. Reconcile only the targets of this rule. *)
  if Path.Build.Table.length indexed > 0
  then
    Targets.Produced.iter_files targets ~f:(fun rel _ ->
      let file = Path.Build.append_local targets.root rel in
      if not (Path.Build.Set.mem current file) then Database.forget indexed file);
  Path.Build.Set.iter current ~f:(fun file ->
    match Path.Build.Table.find indexed file with
    | Some generation when generation = t.generation -> ()
    | Some _ -> Path.Build.Table.set indexed file t.generation
    | None ->
      Workspace_cache.mark_dirty ();
      Path.Build.Table.set indexed file t.generation)
;;

let store ~targets ~head_target ~rule_digest ~dynamic_deps_stages ~targets_digest =
  Database.set head_target { rule_digest; dynamic_deps_stages; targets_digest } targets
;;

module Miss_reason = struct
  type t =
    | No_previous_record
    | Rule_changed of Digest.t * Digest.t
    | Targets_changed
    | Targets_missing
    | Dynamic_deps_changed
    | Always_rerun
    | Error_while_collecting_directory_targets of Targets.Produced.Error.t

  let to_string reason =
    match reason with
    | No_previous_record -> "never seen this target before"
    | Rule_changed (before, after) ->
      sprintf
        "rule or dependencies changed: %s -> %s"
        (Digest.to_string before)
        (Digest.to_string after)
    | Targets_missing -> "target missing from build dir"
    | Targets_changed -> "target changed in build dir"
    | Always_rerun -> "not trying to use the cache"
    | Dynamic_deps_changed -> "dynamic dependencies changed"
    | Error_while_collecting_directory_targets error ->
      sprintf
        "error while collecting directory targets: %s"
        (Targets.Produced.Error.to_string_hum error)
  ;;
end

let compute_target_digests (targets : Targets.Validated.t)
  : (Digest.t Targets.Produced.t, Miss_reason.t) Dune_cache.Hit_or_miss.t
  =
  match Targets.Produced.of_validated targets with
  | Error error -> Miss (Miss_reason.Error_while_collecting_directory_targets error)
  | Ok targets ->
    (match
       Targets.Produced.map_with_errors targets ~f:(fun file ->
         match Database.digest file with
         | None -> Error ()
         | Some { digest; siblings = _; _ } -> Ok digest)
     with
     | Ok produced_targets -> Dune_cache.Hit_or_miss.Hit produced_targets
     | Error _ -> Miss Miss_reason.Targets_missing)
;;

let lookup_impl ~rule_digest ~targets ~env ~build_deps =
  let prev_trace_with_produced_targets =
    match
      (* will be [None] if [head_target] was never built before. *)
      let head_target = Targets.Validated.head targets in
      Database.get head_target
    with
    | None -> Miss Miss_reason.No_previous_record
    | Some prev_trace ->
      (match Digest.equal prev_trace.rule_digest rule_digest with
       | false -> Miss (Miss_reason.Rule_changed (prev_trace.rule_digest, rule_digest))
       | true ->
         (* [compute_target_digests] returns a [Miss] if not all targets are
              available in the workspace-local cache. *)
         (match compute_target_digests targets with
          | Miss reason -> Miss reason
          | Hit produced_targets ->
            if
              Digest.equal
                prev_trace.targets_digest
                (Targets.Produced.digest produced_targets)
            then Hit (prev_trace, produced_targets)
            else Miss Targets_changed))
  in
  match prev_trace_with_produced_targets with
  | Miss reason -> Fiber.return (Miss reason)
  | Hit (prev_trace, produced_targets) ->
    (* CR-someday aalekseyev: If there's a change at one of the last stages,
         we still re-run all the previous stages, which is a bit of a waste. We
         could remember what stage needs re-running and only re-run that (and
         later stages). *)
    let rec loop stages =
      match stages with
      | [] -> Fiber.return (Hit produced_targets)
      | (deps, old_digest) :: rest ->
        let open Fiber.O in
        let* deps = Memo.run (build_deps deps) in
        let new_digest =
          let d = Digest.Manual.create () in
          Dep.Facts.digest deps d ~env;
          Digest.Manual.get d
        in
        if Digest.equal old_digest new_digest
        then loop rest
        else Fiber.return (Miss Miss_reason.Dynamic_deps_changed)
    in
    loop prev_trace.dynamic_deps_stages
;;

let lookup ~always_rerun ~rule_digest ~targets ~env ~build_deps
  : Digest.t Targets.Produced.t option Fiber.t
  =
  let open Fiber.O in
  (if always_rerun
   then Fiber.return (Miss Miss_reason.Always_rerun)
   else lookup_impl ~rule_digest ~targets ~env ~build_deps)
  >>| function
  | Hit result -> Some result
  | Miss reason ->
    let always_emit =
      match reason with
      | Miss_reason.Error_while_collecting_directory_targets _ -> true
      | _ -> false
    in
    let event () =
      let reason = Miss_reason.to_string reason in
      let head_target = Targets.Validated.head targets in
      Dune_trace.Event.Cache.workspace_local_miss ~head:head_target ~reason
    in
    if always_emit
    then Dune_trace.always_emit (event ())
    else Dune_trace.emit ~buffered:true Cache (fun () -> event ());
    None
;;

let remove targets = Database.remove targets
let remove_target = Database.remove_target

let delete_subtree path =
  Database.remove_subtree path;
  Path.rm_rf ~chmod:true (Path.build path)
;;
