open Import

type copy = (Path.t * Path.Build.t) Action_builder.t

(** Source paths keyed by declared destination. Expanding a path may itself
    require dependencies, so leave it to the configuration that needs it. *)
type sources = Path.Build.t option Action_builder.t Path.Build.Map.t

val sources : targets:Targets.Validated.t -> copy list -> sources
val action : src:Path.t -> dst:Path.Build.t -> Action.Full.t

val builder
  :  src:Path.t
  -> dst:Path.Build.t
  -> Action.Full.t Action_builder.With_targets.t
