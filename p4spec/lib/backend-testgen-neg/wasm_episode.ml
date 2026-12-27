module Script = Wasm_interpreter.Script
module Source = Wasm_interpreter.Source
module Harness = Wasm_interface.Script_harness
module Phase = Wasm_phase

let ( let* ) = Result.bind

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
  target_entry : Harness.module_entry;
  invocations : source_group list;
}

let util_pos (position : Source.loc) : Util.Source.pos =
  { file = position.file; line = position.line; column = position.column }

let util_region (region : Source.region) : Util.Source.region =
  { left = util_pos region.left; right = util_pos region.right }

let episode_error region message = Error (Phase.EpisodeError (util_region region, message))

let file_error filename message =
  Error (Phase.EpisodeError (Util.Source.region_of_file filename, message))

let copy_file source destination =
  let input_channel = open_in_bin source in
  Fun.protect
    ~finally:(fun () -> close_in_noerr input_channel)
    (fun () ->
      let output_channel = open_out_bin destination in
      Fun.protect
        ~finally:(fun () -> close_out_noerr output_channel)
        (fun () ->
          let buffer = Bytes.create 4096 in
          let rec loop () =
            match Stdlib.input input_channel buffer 0 (Bytes.length buffer) with
            | 0 -> ()
            | count -> Stdlib.output output_channel buffer 0 count; loop ()
          in
          loop ()))

let copy_artifact ~src_wast ~dst_wast =
  try
    copy_file src_wast dst_wast;
    Ok ()
  with Sys_error message -> file_error src_wast message

let move_artifact ~src_wast ~dst_wast =
  try
    Sys.rename src_wast dst_wast;
    Ok ()
  with Sys_error message -> file_error src_wast message

let remove_artifact wast_path =
  try
    if Sys.file_exists wast_path then Sys.remove wast_path;
    Ok ()
  with Sys_error message -> file_error wast_path message

let syntax_error region message = Error (Phase.SyntaxError (util_region region, message))

let compare_pos (left : Source.loc) (right : Source.loc) =
  match Int.compare left.line right.line with
  | 0 -> Int.compare left.column right.column
  | comparison -> comparison

let line_offsets source =
  let offsets = ref [ 0 ] in
  String.iteri
    (fun index character ->
      if character = '\n' then offsets := (index + 1) :: !offsets)
    source;
  Array.of_list (List.rev !offsets)

let offset_of_pos filename source offsets (position : Source.loc) =
  if position.file <> filename then
    Error ("region belongs to a different source file: " ^ position.file)
  else if position.line <= 0 || position.column < 0 then
    Error "region contains a non-textual source position"
  else
    let line_index = position.line - 1 in
    if line_index >= Array.length offsets then
      Error "region line lies beyond the source file"
    else
      let offset = offsets.(line_index) + position.column in
      let line_end =
        if line_index + 1 = Array.length offsets then String.length source
        else offsets.(line_index + 1) - 1
      in
      if offset > line_end then Error "region column lies beyond its source line"
      else Ok offset

let slice_region filename source offsets (region : Source.region) =
  match
    ( offset_of_pos filename source offsets region.left,
      offset_of_pos filename source offsets region.right )
  with
  | Ok left, Ok right when left <= right -> Ok (String.sub source left (right - left))
  | Ok _, Ok _ -> Error "region has an end before its start"
  | Error message, _ | _, Error message -> Error message

let rec map_result f = function
  | [] -> Ok []
  | item :: rest ->
      let* mapped = f item in
      let* rest = map_result f rest in
      Ok (mapped :: rest)

(* Commands that come from the same form share its region. *)
let group_by_region commands =
  List.fold_right
    (fun (command : Script.command) groups ->
      match groups with
      | (region, commands) :: rest when region = command.at ->
          (region, command :: commands) :: rest
      | _ -> (command.at, [ command ]) :: groups)
    commands []

let rec check_no_overlap = function
  | ((left : Source.region), _) :: (((right : Source.region), _) :: _ as rest)
    ->
      if compare_pos left.right right.left > 0 then
        episode_error right "source groups overlap"
      else check_no_overlap rest
  | _ -> Ok ()

let groups_of_commands filename source commands =
  let offsets = line_offsets source in
  let make_group (ordinal, (region, commands)) =
    match slice_region filename source offsets region with
    | Ok raw_text -> Ok { ordinal; region; raw_text; commands }
    | Error message -> episode_error region message
  in
  let grouped = group_by_region commands in
  let* () = check_no_overlap grouped in
  map_result make_group (List.mapi (fun ordinal group -> (ordinal, group)) grouped)

let read_source filename =
  try
    let channel = open_in_bin filename in
    Fun.protect
      ~finally:(fun () -> close_in_noerr channel)
      (fun () -> Ok (really_input_string channel (in_channel_length channel)))
  with Sys_error message -> file_error filename message

let parse_groups filename =
  let* source = read_source filename in
  let* commands =
    try Ok (Wasm_interface.Parse.parse_commands filename) with
    | Wasm_interpreter.Parse.Syntax (region, message)
    | Wasm_interpreter.Custom.Syntax (region, message) ->
        syntax_error region message
  in
  groups_of_commands filename source commands

let decode_definition definition =
  try Ok (Harness.module_entry_of_definition definition) with
  | Wasm_interpreter.Parse.Syntax (region, message)
  | Wasm_interpreter.Decode.Code (region, message)
  | Wasm_interpreter.Custom.Syntax (region, message) ->
      syntax_error region message

let last_command group = List.nth group.commands (List.length group.commands - 1)

(* The driver is the command that instantiates the target module. *)
let driver_of_command (command : Script.command) =
  match command.it with
  | Script.Instance (_, module_var) -> Some module_var
  | Script.Assertion
      { it =
          ( Script.AssertUninstantiable (module_var, _)
          | Script.AssertUnlinkable (module_var, _) );
        _ } ->
      Some module_var
  | _ -> None

let find_last_driver filename groups =
  let driver_of_group group =
    driver_of_command (last_command group)
    |> Option.map (fun module_var -> (group, module_var))
  in
  match List.rev (List.filter_map driver_of_group groups) with
  | driver :: _ -> Ok driver
  | [] -> file_error filename "script contains no instantiation driver"

let modules_of_group group =
  List.filter_map
    (fun (command : Script.command) ->
      match command.it with
      | Script.Module (module_var, definition) ->
          Some (group, module_var, definition)
      | _ -> None)
    group.commands

let check_module_names modules =
  let rec loop names = function
    | [] -> Ok ()
    | (group, Some (module_var : Script.var), _) :: rest ->
        if List.mem module_var.it names then
          episode_error group.region
            ("duplicate module binding: " ^ module_var.it)
        else loop (module_var.it :: names) rest
    | (_, None, _) :: rest -> loop names rest
  in
  loop [] modules

(* The target is the last module definition of the file. Its driver is in the
   same group, or in the next one when the two are written separately. *)
let find_target filename groups (driver_group, driver_var) =
  let modules = List.concat_map modules_of_group groups in
  let* () = check_module_names modules in
  match List.rev modules with
  | [] -> file_error filename "script contains no module definition"
  | ((group, module_var, _) as target) :: _ ->
      let same_name =
        match ((driver_var : Script.var option), (module_var : Script.var option)) with
        | None, _ -> true
        | Some driver_var, Some module_var -> driver_var.it = module_var.it
        | Some _, None -> false
      in
      if group.ordinal = driver_group.ordinal then Ok target
      else if not same_name then
        episode_error driver_group.region
          "final driver does not resolve to the last module definition"
      else if group.ordinal + 1 <> driver_group.ordinal then
        episode_error driver_group.region
          "explicit target definition and driver are not adjacent source groups"
      else Ok target

let is_invocation (command : Script.command) =
  let is_invoke (action : Script.action) =
    match action.it with Script.Invoke _ -> true | Script.Get _ -> false
  in
  match command.it with
  | Script.Action action -> is_invoke action
  | Script.Assertion
      { it =
          ( Script.AssertReturn (action, _)
          | Script.AssertTrap (action, _)
          | Script.AssertException action );
        _ } ->
      is_invoke action
  | _ -> false

let check_invocations groups =
  match
    List.find_opt
      (fun group -> not (List.for_all is_invocation group.commands))
      groups
  with
  | None -> Ok ()
  | Some group ->
      episode_error group.region
        "unsupported command after the target; expected invoke, \
         assert_return/invoke, assert_trap/invoke, or assert_exception/invoke"

let parse_file filename =
  let* groups = parse_groups filename in
  let* ((driver_group, _) as driver) = find_last_driver filename groups in
  let* target_group, target_module_var, definition =
    find_target filename groups driver
  in
  let* target_entry = decode_definition definition in
  let prefix, rest =
    List.partition (fun group -> group.ordinal < target_group.ordinal) groups
  in
  let target_groups, invocations =
    List.partition (fun group -> group.ordinal <= driver_group.ordinal) rest
  in
  let* () = check_invocations invocations in
  Ok { prefix; target_groups; target_module_var; target_entry; invocations }

let parse_instantiation_file filename =
  let* episode = parse_file filename in
  match episode.invocations with
  | [] -> Ok episode
  | group :: _ ->
      episode_error group.region "final command is not an instantiation driver"

let parse_observation_file ~prefix_paths filename =
  let* prefixes = map_result parse_groups prefix_paths in
  let* groups = parse_groups filename in
  match List.rev groups with
  | [] -> file_error filename "script contains no commands"
  | target_group :: earlier -> (
      match (last_command target_group).it with
      | Script.Assertion { it = Script.AssertInvalid (definition, _); _ } ->
          let* target_entry = decode_definition definition in
          Ok
            { prefix = List.concat prefixes @ List.rev earlier;
              target_groups = [ target_group ];
              target_module_var = None;
              target_entry;
              invocations = [] }
      | _ ->
          episode_error target_group.region
            "final command is not assert_invalid")

let commands_of_groups groups =
  List.concat_map (fun group -> group.commands) groups

let prefix_commands episode = commands_of_groups episode.prefix

let target_value episode = episode.target_entry.Harness.value

(* The target's own module command would re-decode the original definition and
   overwrite the mutated binding, so it is dropped; the instantiation driver
   that follows resolves the module by name. *)
let driver_commands episode =
  episode.target_groups
  |> commands_of_groups
  |> List.filter (fun (command : Script.command) ->
         match command.it with Script.Module _ -> false | _ -> true)

(* Every invocation but the last is replayed only to reach the observed one. *)
let replayed_commands episode =
  match List.rev episode.invocations with
  | [] -> []
  | _ :: earlier -> commands_of_groups (List.rev earlier)

(* The observed invocation runs as a bare action. Its assertion states what the
   unmutated module returned, which a mutated one is not expected to match; the
   phase judges the invocation by whether the specification can execute it. *)
let action_of_command (command : Script.command) : Script.command =
  match command.it with
  | Script.Assertion assertion -> (
      match assertion.it with
      (* AssertTrap appears when re-reading an artifact this phase rendered. *)
      | Script.AssertReturn (action, _)
      | Script.AssertTrap (action, _)
      | Script.AssertExhaustion (action, _)
      | Script.AssertException action ->
          { Source.it = Script.Action action; at = command.at }
      | _ -> command)
  | _ -> command

let observed_commands episode =
  match List.rev episode.invocations with
  | observed :: _ -> List.map action_of_command observed.commands
  | [] -> []

let mutation_root mutated_module =
  Wasm_interface.Construct.il_of_list "module" (fun value -> value) [ mutated_module ]

let module_entry_of_value (value : Lang.Il.value) =
  try
    let module_ = Wasm_interface.Deconstruct.sl_to_module value in
    Ok Harness.{ module_; custom = []; value }
  with
  | Failure message
  | Invalid_argument message ->
      Error (Phase.HarnessFailure (Util.Source.no_region, message))
  | Util.Error.RuntimeError (at, message) ->
      Error (Phase.HarnessFailure (at, message))
  | Z.Overflow ->
      Error
        (Phase.HarnessFailure
           (Util.Source.no_region,
            "integer conversion overflow while reconstructing mutated module"))

let prepare runtime episode mutated_target =
  if Inst.Hook.is_active () then
    Error
      (Phase.HarnessFailure
         (Util.Source.no_region,
          "instrumentation handler leaked from an earlier run"))
  else (
    Wasm_interface.Builtin_hooks.init ();
    try
      let state =
        Harness.run_commands runtime (Harness.initial_state ())
          (prefix_commands episode)
      in
      match module_entry_of_value mutated_target with
      | Error _ as error -> error
      | Ok entry ->
          Ok
            ( Harness.bind_module_entry state episode.target_module_var entry,
              entry )
    with
    | Util.Error.InterpError (at, message) ->
        Error (Phase.EpisodeError (at, message)))
