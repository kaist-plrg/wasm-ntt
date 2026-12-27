module Episode = Wasm_episode
module Phase = Wasm_phase
module Sexpr = Wasm_interpreter.Sexpr

let module_sexpr ~is_definition module_var
    (entry : Wasm_interface.Script_harness.module_entry) =
  Wasm_interpreter.Arrange.module_with_var_opt is_definition module_var
    (entry.module_, entry.custom)

let render_sexprs sexprs =
  sexprs
  |> List.map (Wasm_interpreter.Sexpr.to_string 80)
  |> String.concat "\n"

let mutated_entry mutated_module = Episode.module_entry_of_value mutated_module

let render_validation ~mutated_module ~valid =
  match mutated_entry mutated_module with
  | Error _ as error -> error
  | Ok entry ->
      let module_sexpr = module_sexpr ~is_definition:false None entry in
      let target =
        if valid then module_sexpr
        else
          Sexpr.Node
            ("assert_invalid", [ module_sexpr; Sexpr.Atom (Wasm_interpreter.Arrange.string "") ])
      in
      Ok (render_sexprs [ target ])

let raw_texts groups = List.map (fun group -> group.Episode.raw_text) groups

let prefix_and_target (episode : Episode.t) mutated_module =
  Result.map
    (fun entry ->
      let target =
        module_sexpr ~is_definition:false episode.target_module_var entry
      in
      raw_texts episode.prefix @ [ render_sexprs [ target ] ])
    (mutated_entry mutated_module)

let render_instantiation ~episode ~mutated_module =
  Result.map (String.concat "\n") (prefix_and_target episode mutated_module)

(* A stuck invocation has no outcome to assert. It is emitted as assert_trap:
   that is what a complete semantics does with the same program, which is what
   makes the discrepancy checkable against the unmodified specification. *)
let assertion_of_result result action =
  match result with
  | Phase.InvokeStuck _ | Phase.InvokeTrapped _ ->
      Sexpr.Node
        ( "assert_trap",
          [ action; Sexpr.Atom (Wasm_interpreter.Arrange.string "") ] )
  | Phase.InvokeThrown _ -> Sexpr.Node ("assert_exception", [ action ])
  | Phase.InvokeReturned _ | Phase.NotInvoked _ -> action

let render_invocation ~(episode : Episode.t) ~result ~mutated_module =
  let replayed =
    match List.rev episode.invocations with
    | [] -> []
    | _ :: earlier -> raw_texts (List.rev earlier)
  in
  let observed =
    Episode.observed_commands episode
    |> List.filter_map (fun (command : Wasm_interpreter.Script.command) ->
           match command.it with
           | Wasm_interpreter.Script.Action act ->
               Some
                 (assertion_of_result result
                    (Wasm_interpreter.Arrange.action `Textual act))
           | _ -> None)
  in
  Result.map
    (fun texts ->
      String.concat "\n" (texts @ replayed @ [ render_sexprs observed ]))
    (prefix_and_target episode mutated_module)
