open Util.Error
open Util.Source

module Episode = Wasm_episode
module Harness = Wasm_interface.Script_harness
module Phase = Wasm_phase
module Sim = Runtime.Sim.Signature
module DCov = Coverage.Dangling.Single
module Dep = Runtime.Testgen_neg.Dep

type env = {
  simulator : (module Sim.SIM);
  spec : Sim.spec;
  runtime : Harness.runtime;
}

let make_env ~simulator ~spec =
  { simulator; spec; runtime = Harness.{ simulator } }

let util_region (region : Wasm_interpreter.Source.region) =
  let pos (position : Wasm_interpreter.Source.loc) =
    { file = position.file; line = position.line; column = position.column }
  in
  { left = pos region.left; right = pos region.right }

let parse_validation_file filename =
  try Ok (Wasm_interface.Parse.parse_file filename) with
  | Wasm_interpreter.Parse.Syntax (region, message)
  | Wasm_interpreter.Decode.Code (region, message)
  | Wasm_interpreter.Custom.Syntax (region, message) ->
      Error (Phase.SyntaxError (util_region region, message))

let validation_category = function
  | Phase.ValidationAccepted -> "validation accepted"
  | Phase.ValidationRejected _ -> "validation rejected"

let check_validation_expectation expectation result =
  let matches =
    match (expectation, result) with
    | Wasm_interface.Parse.Positive, Phase.ValidationAccepted
    | Wasm_interface.Parse.Negative, Phase.ValidationRejected _ -> true
    | _ -> false
  in
  if matches then Ok ()
  else
    let expected =
      match expectation with
      | Wasm_interface.Parse.Positive -> "validation accepted"
      | Wasm_interface.Parse.Negative -> "validation rejected"
    in
    Error
      (Phase.EpisodeError
         ( no_region,
           "validation expectation mismatch: expected " ^ expected ^ ", got "
           ^ validation_category result ))

let classify_validation (relation_result : Sim.rel_result) coverage graph =
  match relation_result with
  | Pass _ -> Ok (Phase.ValidationAccepted, coverage, graph)
  | Fail (at, message) ->
      Ok
        ( Phase.ValidationRejected
            { relation = "Modules_ok"; at; message },
          coverage,
          graph )

let evaluate_validation_with_dangling env module_list =
  try
    let result, coverage =
      Runner.eval_rel_with_dangling ~simulator:env.simulator ~spec:env.spec
        ~root:module_list ~relname:"Modules_ok" ~inputs:[ module_list ]
    in
    classify_validation result coverage ()
    |> Result.map (fun (result, coverage, ()) -> (result, coverage))
  with
  | InterpError (at, message) -> Error (Phase.HarnessFailure (at, message))

let evaluate_validation_with_dangling_and_vdg ~derive env module_list =
  try
    let result, coverage, graph =
      Runner.eval_rel_with_dangling_and_vdg ~derive
        ~simulator:env.simulator ~spec:env.spec ~root:module_list
        ~relname:"Modules_ok" ~inputs:[ module_list ]
    in
    classify_validation result coverage graph
  with
  | InterpError (at, message) -> Error (Phase.HarnessFailure (at, message))

(* Running a target

   The instantiation and invocation phases run the same steps. They differ only
   in where they stop and which relation they measure:

     1. run the commands before the target       (Episode.prepare)
     2. type-check the target                    Module_ok
     3. look up its imports
     4. instantiate it                           Init_with_store_ok
        -- the instantiation phase measures this and stops
     5. run the invocations but the last         Invoke
     6. run the last invocation                  Invoke
        -- the invocation phase measures this

   A target that fails step 2 or 3 is never instantiated. *)

let ( let* ) = Result.bind

(* No rule of the relation applies. A separate exception, because the script
   runner reports everything else that goes wrong as an [InterpError]. *)
exception Stuck of Phase.relation_failure

let run_relation (session : Runner.vdg_session) ~relname inputs =
  match session.step ~relname ~inputs with
  | Pass outputs -> outputs
  | Fail (at, message) ->
      raise (Stuck { Phase.relation = relname; at; message })

(* Step 2 *)
let validate_target env (target : Harness.module_entry) =
  let module Simulator = (val env.simulator : Sim.SIM) in
  match Simulator.Interp.eval_rel "Module_ok" [ target.value ] with
  | Pass _ -> Ok ()
  | Fail (at, message) ->
      Error (Phase.TargetRejected { relation = "Module_ok"; at; message })

(* Step 3 *)
let resolve_target_imports state (target : Harness.module_entry) =
  match Harness.resolve_imports no_region state target.module_ with
  | Ok externaddrs -> Ok (Harness.externaddr_list externaddrs)
  | Error (Harness.UnknownImport message) ->
      Error (Phase.ImportResolutionFailed { message })

(* Step 4 *)
let instantiate session inputs =
  match run_relation session ~relname:"Init_with_store_ok" inputs with
  | outputs -> Phase.instantiation_result_of_outputs outputs
  | exception Stuck failure -> Ok (Phase.InitRelationFailed failure)

(* Steps 5 and 6 *)
let invoke (session : Runner.vdg_session) env state ~earlier ~last =
  let eval_relation = run_relation session in
  try
    let state = Harness.run_commands ~eval_relation env.runtime state earlier in
    session.set_coverage_enabled true;
    Phase.invocation_result_of_outcome
      (Harness.run_action ~eval_relation env.runtime state last)
  with Stuck failure -> Phase.InvokeStuck failure

(* Runs steps 1 to 3, then [run] on what [Init_with_store_ok] takes. [rejected]
   turns the reason a target never gets that far into a result. *)
let run_target ?(check_target = true) ~vdg ~derive ~rejected ~run env episode
    mutated_target =
  try
    let* state, target = Episode.prepare env.runtime episode mutated_target in
    let init_inputs =
      let* () = if check_target then validate_target env target else Ok () in
      let* imports = resolve_target_imports state target in
      Ok [ state.Harness.store; target.value; imports ]
    in
    match init_inputs with
    | Error reason -> Ok (rejected reason, None, None)
    | Ok init_inputs ->
        Runner.with_vdg_session ~vdg ~derive ~simulator:env.simulator
          ~spec:env.spec ~root:(Episode.mutation_root mutated_target)
          (fun session ->
            let* result = run session state init_inputs in
            Ok (result, Some (session.read_coverage ()), session.graph))
  with
  | InterpError (at, message) -> Error (Phase.HarnessFailure (at, message))
  | Z.Overflow ->
      Error
        (Phase.HarnessFailure
           (no_region, "integer conversion overflow while running the target"))

let evaluate_instantiation ?check_target ?(vdg = false) ?(derive = false) =
  run_target ?check_target ~vdg ~derive ~rejected:Fun.id
    ~run:(fun session _state init_inputs -> instantiate session init_inputs)

(* The dependency graph spans steps 4 to 6 although only step 6 is measured: a
   close miss there backtracks to the target through the store that the earlier
   steps built. *)
let evaluate_invocation ?(vdg = false) ?(derive = false) env episode =
  let run session state init_inputs =
    session.Runner.set_coverage_enabled false;
    let* instantiation = instantiate session init_inputs in
    match (instantiation, Episode.last_invocation episode) with
    | Phase.Instantiated { module_inst; store }, Some last ->
        let state =
          Harness.bind_instance no_region
            (Episode.instance_var episode)
            { module_inst; store } state
        in
        let earlier =
          Episode.commands_of_groups (Episode.earlier_invocations episode)
        in
        Ok (invoke session env state ~earlier ~last)
    | _ -> Ok (Phase.NotInvoked instantiation)
  in
  run_target ~vdg ~derive
    ~rejected:(fun reason -> Phase.NotInvoked reason)
    ~run env episode

type invocation_observation = {
  command_index : int;
  relation : string;
  coverage : DCov.t;
}

let observe_invocation_with_dangling env
    (episode : Episode.t) ~on_observation =
  if Inst.Hook.is_active () then
    Error
      (Phase.HarnessFailure
         (no_region, "instrumentation handler leaked from an earlier run"))
  else (
    Wasm_interface.Builtin_hooks.init ();
    try
      let state =
        Harness.run_commands env.runtime (Harness.initial_state ())
          (Episode.prefix_commands episode)
      in
      let root =
        Episode.mutation_root (Episode.target_value episode)
      in
      let run_group state (group : Episode.source_group) =
        let observations = ref [] in
        let eval_relation ~relname inputs =
          if
            String.equal relname "Init_with_store_ok"
            || String.equal relname "Invoke"
          then
            let relation_result, coverage =
              Runner.eval_rel_with_dangling ~simulator:env.simulator
                ~spec:env.spec ~root ~relname ~inputs
            in
            match relation_result with
            | Pass outputs ->
                observations :=
                  { command_index = group.ordinal + 1; relation = relname; coverage }
                  :: !observations;
                outputs
            | Fail (at, message) ->
                error_interp at (relname ^ " failed: " ^ message)
          else Harness.eval_dynamic_rel env.runtime relname inputs
        in
        let state =
          Harness.run_commands ~eval_relation env.runtime state group.commands
        in
        List.rev !observations |> List.iter on_observation;
        state
      in
      let state =
        List.fold_left run_group state episode.target_groups
      in
      ignore (List.fold_left run_group state episode.invocations);
      Ok ()
    with
    | InterpError (at, message) ->
        Error (Phase.HarnessFailure (at, message))
    | Z.Overflow ->
        Error
          (Phase.HarnessFailure
             (no_region, "integer conversion overflow during invocation boot")))
