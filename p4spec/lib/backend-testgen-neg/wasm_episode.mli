module Script = Wasm_interpreter.Script
module Source = Wasm_interpreter.Source

(* One parenthesized form of the file: its text and the commands it stands for.
   [(module ...)] is one group of two commands, a definition and an instance. *)
type source_group = {
  ordinal : int;
  region : Source.region;
  raw_text : string;
  commands : Script.command list;
}

(* A seed file, in file order: the groups before the target module, the target
   with the command that instantiates it, and the invocations after that. *)
type t = {
  prefix : source_group list;
  target_groups : source_group list;
  target_module_var : Script.var option;
  target_entry : Wasm_interface.Script_harness.module_entry;
  invocations : source_group list;
}

val parse_file : string -> (t, Wasm_phase.phase_error) result

(* [parse_file] for a seed that must end with its target. *)
val parse_instantiation_file : string -> (t, Wasm_phase.phase_error) result

val parse_observation_file :
  prefix_paths:string list -> string -> (t, Wasm_phase.phase_error) result
val copy_artifact :
  src_wast:string -> dst_wast:string -> (unit, Wasm_phase.phase_error) result
val move_artifact :
  src_wast:string -> dst_wast:string -> (unit, Wasm_phase.phase_error) result
val remove_artifact : string -> (unit, Wasm_phase.phase_error) result
val prefix_commands : t -> Script.command list
val target_value : t -> Lang.Il.value
val commands_of_groups : source_group list -> Script.command list
val instance_var : t -> Script.var option
val earlier_invocations : t -> source_group list
val last_invocation : t -> Script.action option
val mutation_root : Lang.Il.value -> Lang.Il.value
val module_entry_of_value :
  Lang.Il.value ->
  (Wasm_interface.Script_harness.module_entry, Wasm_phase.phase_error) result
val prepare :
  Wasm_interface.Script_harness.runtime ->
  t ->
  Lang.Il.value ->
  ((Wasm_interface.Script_harness.state *
    Wasm_interface.Script_harness.module_entry),
   Wasm_phase.phase_error)
  result
