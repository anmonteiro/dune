open Import

module DB : sig
  val load_destinations : unit -> Path.Build.t list Path.Build.Map.t
  val artifacts : Dune_engine.Build_config.artifact_index
end

val action : Context.t -> src:Path.t -> dst:Path.Build.t -> Action.Full.t

val builder
  :  Context.t
  -> src:Path.t
  -> dst:Path.Build.t
  -> Action.Full.t Action_builder.With_targets.t
