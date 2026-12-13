open Import

type copy = (Path.t * Path.Build.t) Action_builder.t
type sources = Path.Build.t option Action_builder.t Path.Build.Map.t

let sources ~targets = function
  | [] -> Path.Build.Map.empty
  | copies ->
    (* An explicit target can be copied inside [no-infer]. Conversely, a
       temporary copy in the sandbox need not be a target of the rule. *)
    let open Action_builder.O in
    let by_target =
      Action_builder.memoize
        "copy sources"
        (let+ copies = Action_builder.all copies in
         List.fold_right copies ~init:Path.Build.Map.empty ~f:(fun (src, dst) acc ->
           Path.Build.Map.set acc dst src))
    in
    Targets.Validated.fold
      targets
      ~init:Path.Build.Map.empty
      ~dir:(fun _ acc -> acc)
      ~file:(fun dst acc ->
        let source =
          let+ by_target in
          Option.bind (Path.Build.Map.find by_target dst) ~f:Path.as_in_build_dir
        in
        Path.Build.Map.set acc dst source)
;;

let line_directive ~filename:fn ~line_number =
  let directive = if Foreign_language.has_foreign_extension ~fn then "line" else "" in
  sprintf "#%s %d %S\n" directive line_number fn
;;

module Spec = struct
  type ('path, 'target) t = 'path * 'target

  let name = "copy-line-directive"
  let version = 4
  let runs_process = false
  let can_run_in_action_runner = false
  let bimap (src, dst) f g = f src, g dst
  let is_useful_to_memoize = true
  let encode (src, dst) path target : Sexp.t = List [ path src; target dst ]

  let action (src, dst) ~ectx:_ ~eenv:_ =
    Io.with_file_in src ~f:(fun ic ->
      Path.build dst
      |> Io.with_file_out ~f:(fun oc ->
        let fn = Path.drop_optional_build_context_maybe_sandboxed src in
        output_string oc (line_directive ~filename:(Path.to_string fn) ~line_number:1);
        Io.copy_channels ic oc));
    Fiber.return ()
  ;;
end

module A = Action_ext.Make (Spec)

let action ~src ~dst = Action.Full.make (A.action (src, dst))

let builder ~src ~dst =
  let open Action_builder.O in
  Action_builder.with_file_targets
    ~file_targets:[ dst ]
    (Action_builder.path src >>> Action_builder.return (action ~src ~dst))
;;
