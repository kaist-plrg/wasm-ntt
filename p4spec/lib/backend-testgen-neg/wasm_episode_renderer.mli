val render_validation :
  mutated_module:Lang.Il.value ->
  valid:bool ->
  (string, Wasm_phase.phase_error) result

val render_invocation :
  episode:Wasm_episode.t ->
  result:Wasm_phase.invocation_result ->
  mutated_module:Lang.Il.value ->
  (string, Wasm_phase.phase_error) result

val render_instantiation :
  episode:Wasm_episode.t ->
  mutated_module:Lang.Il.value ->
  (string, Wasm_phase.phase_error) result
