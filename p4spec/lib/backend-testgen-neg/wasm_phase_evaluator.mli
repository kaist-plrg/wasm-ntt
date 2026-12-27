module Sim = Runtime.Sim.Signature

type env = {
  simulator : (module Sim.SIM);
  spec : Sim.spec;
  runtime : Wasm_interface.Script_harness.runtime;
}

val make_env : simulator:(module Sim.SIM) -> spec:Sim.spec -> env

val parse_validation_file :
  string ->
  ((Lang.Il.value * Wasm_interface.Parse.expectation), Wasm_phase.phase_error)
  result

val evaluate_validation_with_dangling :
  env ->
  Lang.Il.value ->
  (Wasm_phase.validation_result * Coverage.Dangling.Single.t, Wasm_phase.phase_error)
  result

val evaluate_validation_with_dangling_and_vdg :
  derive:bool ->
  env ->
  Lang.Il.value ->
  (Wasm_phase.validation_result * Coverage.Dangling.Single.t *
   Runtime.Testgen_neg.Dep.Graph.t,
   Wasm_phase.phase_error)
  result

(* Both run the target once and return the result with what was measured:
   [Init_with_store_ok] for an instantiation, the last [Invoke] for an
   invocation. Nothing is measured for a target that is rejected before
   [Init_with_store_ok].

   [vdg] also returns the dependency graph, which only seeds need. *)

(* [check_target] (default true) rejects a target that [Module_ok] rejects. *)
val evaluate_instantiation :
  ?check_target:bool ->
  ?vdg:bool ->
  ?derive:bool ->
  env ->
  Wasm_episode.t ->
  Lang.Il.value ->
  ( Wasm_phase.instantiation_result * Coverage.Dangling.Single.t option *
    Runtime.Testgen_neg.Dep.Graph.t option,
    Wasm_phase.phase_error )
  result

val evaluate_invocation :
  ?vdg:bool ->
  ?derive:bool ->
  env ->
  Wasm_episode.t ->
  Lang.Il.value ->
  ( Wasm_phase.invocation_result * Coverage.Dangling.Single.t option *
    Runtime.Testgen_neg.Dep.Graph.t option,
    Wasm_phase.phase_error )
  result

type invocation_observation = {
  command_index : int;
  relation : string;
  coverage : Coverage.Dangling.Single.t;
}

val observe_invocation_with_dangling :
  env ->
  Wasm_episode.t ->
  on_observation:(invocation_observation -> unit) ->
  (unit, Wasm_phase.phase_error) result

val check_validation_expectation :
  Wasm_interface.Parse.expectation ->
  Wasm_phase.validation_result ->
  (unit, Wasm_phase.phase_error) result
