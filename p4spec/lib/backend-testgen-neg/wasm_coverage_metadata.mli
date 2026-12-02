type spec_identity = { spec_digest : string; reference_commit : string }

type coverage_metadata = {
  schema : int;
  phase : Config.wasm_phase;
  coverage_relations : string list;
  oracle : string;
  spec : spec_identity;
}

(* The digest of the specification files, in the given order, and the upstream
   commit of the bundled reference interpreter. Raises Sys_error. *)
val spec_identity_of_files : string list -> spec_identity

val metadata_path : string -> string
val temporary_path : string -> string

val write :
  ?coverage_relations:string list ->
  spec:spec_identity ->
  phase:Config.wasm_phase ->
  string ->
  (unit, Wasm_phase.phase_error) result

(* [validate] and [read] reject metadata whose specification identity is not
   [spec]. *)
val validate :
  spec:spec_identity ->
  phase:Config.wasm_phase ->
  string ->
  (unit, Wasm_phase.phase_error) result

val read :
  spec:spec_identity ->
  phase:Config.wasm_phase ->
  string ->
  (coverage_metadata, Wasm_phase.phase_error) result
