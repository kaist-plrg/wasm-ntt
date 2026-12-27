open Domain
open Lib
open Lang
open Sl
open Util.Source
module DCov_single = Coverage.Dangling.Single
module DCov_multi = Coverage.Dangling.Multi
module Type = Runtime.Type
open Runtime.Testgen_neg
open Envs
module Sim = Runtime.Sim.Signature

type wasm_phase = Validation | Instantiation | Invocation

let wasm_phase_of_string = function
  | "validation" -> Ok Validation
  | "instantiation" -> Ok Instantiation
  | "invocation" -> Ok Invocation
  | value ->
      Error
        (Format.sprintf
           "unknown Wasm testgen phase %S (expected validation, instantiation \
            or invocation)"
           value)

let string_of_wasm_phase = function
  | Validation -> "validation"
  | Instantiation -> "instantiation"
  | Invocation -> "invocation"

(* Invocation instantiates its target before invoking it, but measures only the
   observed invocation. *)
let coverage_relation = function
  | Validation -> "Modules_ok"
  | Instantiation -> "Init_with_store_ok"
  | Invocation -> "Invoke"

(* Hyperparameters for the fuzzing loop *)

(* Max number of seeds per dangle *)
let samples_close_miss = 3

(* Max number of related vids to derive from per seed *)
let samples_related_vid = 10

(* Max number of close-ASTs per seed *)
let samples_derivation_source = 10

(* Max number of mutation trials per close-AST *)
let trials_mutation = 10

(* Probability of stacking a declaration splice on a primary Wasm mutation *)
let splice_probability = 0.5

(* Trials per seed *)
let trials_seed = 50

(* Timeout per seed *)
let timeout_seed = 30

(* Environment for the spec *)
type specenv = {
  simulator : (module Sim.SIM);
  printer : Sl.value -> string;
  spec : Sim.spec;
  relname : string;
  tdenv : TDEnv.t;
  mixopenv : MixopEnv.t;
  includes_p4 : string list;
}

type wasm_specenv = {
  simulator : (module Sim.SIM);
  printer : Sl.value -> string;
  spec : Sim.spec;
  phase : wasm_phase;
  tdenv : TDEnv.t;
  mixopenv : MixopEnv.t;
}

(* Storage for generated files *)

type storage = {
  dirname_gen : string;
  dirname_log : string;
  dirname_query : string;
  dirname_close_miss_p4 : string;
  dirname_welltyped_p4 : string;
  dirname_illtyped_p4 : string;
  dirname_stuck_wasm : string;
  dirname_completed_wasm : string;
}

(* Seed for the fuzz campaign *)

type seed = { mutable cover : DCov_multi.Cover.t }

(* Configuration for the fuzz campaign *)

type wasm_focus = { iid : iid; filename_wasm : string }

type wasm_budget = WasmFuel of int | WasmTimeout of int

type t = {
  rand : int;
  modes : Modes.t;
  specenv : specenv;
  storage : storage;
  seed : seed;
}

type tw = {
  rand : int;
  modes : Modes.t;
  specenv : wasm_specenv;
  storage : storage;
  seed : seed;
  focus : wasm_focus option;
  (* Dangling premises to fuzz; empty means all *)
  targets : IIdSet.t;
  mutation : Mutate.options;
  repeat : Wasm_repeat.t;
  (* Seconds one candidate may take before it is skipped; 0 is off *)
  candidate_timeout : int;
}

(* Load mixop groups into the environment *)

let load_mixops (mixopenv : MixopEnv.t) (def : def) : MixopEnv.t =
  match def.it with
  | TypD (id, _, deftyp, _) -> (
      match deftyp.it with
      | VariantT typcases ->
          let nottyps = List.map (fun (nottyp, _, _) -> nottyp) typcases in
          let insert_into_groups (typed_groups : (typ list * MixIdSet.t) list)
              (nottyp : nottyp) : (typ list * MixIdSet.t) list =
            let mixop, typs = Mixfix.split nottyp.it in
            let rec insert_into_groups' typed_group = function
              | [] -> (typs, MixIdSet.singleton mixop) :: typed_group
              | (typs_found, group) :: rest ->
                  if List.equal Sl.Eq.eq_typ typs typs_found then
                    (typs, MixIdSet.add mixop group)
                    :: (List.rev typed_group @ rest)
                  else insert_into_groups' ((typs, group) :: typed_group) rest
            in
            insert_into_groups' [] typed_groups
          in
          let typed_groups_new =
            List.fold_left insert_into_groups [] nottyps
            |> List.filter (fun (_, mixop_group) ->
                   MixIdSet.cardinal mixop_group > 1)
          in
          if List.length typed_groups_new = 0 then mixopenv
          else
            let mixop_family_orig =
              MixopEnv.find_opt id mixopenv
              |> Option.value ~default:Mixops.Family.empty
            in
            let mixop_family =
              List.fold_left
                (fun mixop_family (_, mixop_group) ->
                  Mixops.Family.add mixop_group mixop_family)
                mixop_family_orig typed_groups_new
            in
            MixopEnv.add id mixop_family mixopenv
      | PlainT { it = VarT (id_alias, _); _ } ->
          let mixop_family =
            MixopEnv.find_opt id_alias mixopenv
            |> Option.value ~default:Mixops.Family.empty
          in
          MixopEnv.add id mixop_family mixopenv
      | _ -> mixopenv)
  | _ -> mixopenv

(* Load type definitions into the environment *)

let load_def (tdenv : TDEnv.t) (def : def) : TDEnv.t =
  match def.it with
  | ExternTypD (id, _) ->
      let td = Type.Typdef.Extern in
      TDEnv.add id td tdenv
  | TypD (id, tparams, deftyp, _) ->
      let td = Type.Typdef.Defined (tparams, deftyp) in
      TDEnv.add id td tdenv
  | _ -> tdenv

let concrete_alias_of_hints (hints : hint list) : id option =
  match hints with
  | { hintid; hintexp } :: _ when hintid.it = "concrete" ->
      (match hintexp.it with
      | TextE id_alias -> Some (id_alias $ no_region)
      | _ -> failwith "Expected concrete hint to have text expression")
  | _ -> None

let update_def_alias (tdenv : TDEnv.t) (def : def) : TDEnv.t =
  match def.it with
  | ExternTypD _ -> tdenv
  | TypD (id, _, _, hints) ->
      let id_alias_opt = concrete_alias_of_hints hints in
      (match id_alias_opt with
      | Some id_alias when TDEnv.mem id_alias tdenv ->
        let td_alias = TDEnv.find id_alias tdenv in
        TDEnv.add id td_alias tdenv
      | _ -> tdenv)
  | _ -> tdenv

(* Loader *)

let load_spec (tdenv : TDEnv.t) (mixopenv : MixopEnv.t) (spec : spec) :
    TDEnv.t * MixopEnv.t =
  let tdenv = List.fold_left load_def tdenv spec in
  let mixopenv = List.fold_left load_mixops mixopenv spec in
  (tdenv, mixopenv)

let load_wasm_spec (tdenv : TDEnv.t) (mixopenv : MixopEnv.t) (spec : spec) :
    TDEnv.t * MixopEnv.t =
  let tdenv = List.fold_left load_def tdenv spec in
  let tdenv = List.fold_left update_def_alias tdenv spec in
  let mixopenv = List.fold_left load_mixops mixopenv spec in
  (tdenv, mixopenv)

(* Constructor *)

let init_specenv (spec : spec) (relname : string) (includes_p4 : string list) :
    specenv =
  let (module Simulator : Sim.SIM) = Backend_sim.Build.gen_p4_placeholder () in
  Simulator.init (Sim.SL spec);
  let simulator = (module Simulator : Sim.SIM) in
  let printer value_program =
    Simulator.Interface.unparse_program value_program
  in
  let tdenv, mixopenv = load_spec TDEnv.empty MixopEnv.empty spec in
  let spec = Sim.SL spec in
  { simulator; printer; spec; relname; tdenv; mixopenv; includes_p4 }

let init_wasm_specenv (spec : spec) (phase : wasm_phase) : wasm_specenv =
  let (module Simulator : Sim.SIM) = Backend_sim.Build.gen_p4_placeholder () in
  Simulator.init (Sim.SL spec);
  let simulator = (module Simulator : Sim.SIM) in
  let printer value_program =
    value_program
    |> Wasm_interface.Deconstruct.sl_to_list
         Wasm_interface.Deconstruct.sl_to_module
    |> List.map (fun wasm_module ->
           (wasm_module, [])
           |> Wasm_interpreter.Arrange.module_with_custom
           |> Wasm_interpreter.Sexpr.to_string 80)
    |> String.concat "\n"
  in
  let tdenv, mixopenv = load_wasm_spec TDEnv.empty MixopEnv.empty spec in
  let spec = Sim.SL spec in
  { simulator; printer; spec; phase; tdenv; mixopenv }

(* Validation (and P4) sorts results by what the type system says; the execution
   phases only keep well-typed modules and sort them by how execution ends. *)
let init_storage ?(phase = Validation) (dirname_gen : string) : storage =
  Util.Filesys.mkdir dirname_gen;
  let dirname_log = dirname_gen ^ "/log" in
  Util.Filesys.mkdir dirname_log;
  let dirname_query = dirname_gen ^ "/query" in
  Util.Filesys.mkdir dirname_query;
  let dirname_close_miss_p4 = dirname_gen ^ "/closemiss" in
  Util.Filesys.mkdir dirname_close_miss_p4;
  let dirname_welltyped_p4 = dirname_gen ^ "/welltyped" in
  let dirname_illtyped_p4 = dirname_gen ^ "/illtyped" in
  let dirname_stuck_wasm = dirname_gen ^ "/stuck" in
  let dirname_completed_wasm = dirname_gen ^ "/completed" in
  (match phase with
  | Validation -> [ dirname_welltyped_p4; dirname_illtyped_p4 ]
  | Instantiation | Invocation ->
      [ dirname_stuck_wasm; dirname_completed_wasm ])
  |> List.iter Util.Filesys.mkdir;
  {
    dirname_gen;
    dirname_log;
    dirname_query;
    dirname_close_miss_p4;
    dirname_welltyped_p4;
    dirname_illtyped_p4;
    dirname_stuck_wasm;
    dirname_completed_wasm;
  }

let directory_for_output_category storage = function
  | Wasm_policy.ValidationValid -> storage.dirname_welltyped_p4
  | Wasm_policy.ValidationInvalid -> storage.dirname_illtyped_p4
  | Wasm_policy.Stuck -> storage.dirname_stuck_wasm
  | Wasm_policy.Completed -> storage.dirname_completed_wasm
  | Wasm_policy.CloseMiss -> storage.dirname_close_miss_p4

let init_seed (cover : DCov_multi.t) : seed = { cover }

let init (randseed : int option) (modes : Modes.t) (specenv : specenv)
    (storage : storage) (seed : seed) : t =
  let rand = Option.value ~default:2025 randseed in
  Random.init rand;
  { rand; modes; specenv; storage; seed }

let initw ?(focus : wasm_focus option = None)
    ?(targets : IIdSet.t = IIdSet.empty)
    ?(mutation : Mutate.options = Mutate.default_options)
    ?(repeat : Wasm_repeat.options = Wasm_repeat.default_options)
    ?(candidate_timeout : int = 0) (randseed : int option) (modes : Modes.t)
    (specenv : wasm_specenv) (storage : storage) (seed : seed) : tw =
  let rand = Option.value ~default:2026 randseed in
  Random.init rand;
  {
    rand;
    modes;
    specenv;
    storage;
    seed;
    focus;
    targets;
    mutation;
    repeat = Wasm_repeat.create repeat;
    candidate_timeout;
  }

let is_target (config : tw) (iid : iid) : bool =
  IIdSet.is_empty config.targets || IIdSet.mem iid config.targets

(* Seed updater *)

let update_hit_seed (config : t) (filename_p4 : string) (welltyped : bool)
    (iids_hit : IIdSet.t) : unit =
  let cover_seed = config.seed.cover in
  let cover_seed =
    IIdSet.fold
      (fun iid_hit cover_seed ->
        let branch : DCov_multi.Branch.t =
          DCov_multi.Cover.find iid_hit cover_seed
        in
        let branch =
          match branch.status with
          | Hit (likely, filenames_p4) ->
              let likely = likely && not welltyped in
              let filenames_p4 = filename_p4 :: filenames_p4 in
              DCov_multi.Branch.
                { branch with status = Hit (likely, filenames_p4) }
          | _ ->
              let likely = not welltyped in
              let filenames_p4 = [ filename_p4 ] in
              DCov_multi.Branch.
                { branch with status = Hit (likely, filenames_p4) }
        in
        DCov_multi.Cover.add iid_hit branch cover_seed)
      iids_hit cover_seed
  in
  config.seed.cover <- cover_seed

let update_hit_seedw (config : tw) (filename_wasm : string) (welltyped : bool)
    (iids_hit : IIdSet.t) : unit =
  let cover_seed = config.seed.cover in
  let cover_seed =
    IIdSet.fold
      (fun iid_hit cover_seed ->
        let branch : DCov_multi.Branch.t =
          DCov_multi.Cover.find iid_hit cover_seed
        in
        let branch =
          match branch.status with
          | Hit (likely, filenames_wasm) ->
              let likely = likely && not welltyped in
              let filenames_wasm = filename_wasm :: filenames_wasm in
              DCov_multi.Branch.
                { branch with status = Hit (likely, filenames_wasm) }
          | _ ->
              let likely = not welltyped in
              let filenames_wasm = [ filename_wasm ] in
              DCov_multi.Branch.
                { branch with status = Hit (likely, filenames_wasm) }
        in
        DCov_multi.Cover.add iid_hit branch cover_seed)
      iids_hit cover_seed
  in
  config.seed.cover <- cover_seed

let update_close_miss_seed (config : t) (filename_p4 : string)
    (iids_close_miss : IIdSet.t) : unit =
  let cover_seed = config.seed.cover in
  let cover_seed =
    IIdSet.fold
      (fun iid_close_miss cover_seed ->
        let branch = DCov_multi.Cover.find iid_close_miss cover_seed in
        let branch =
          DCov_multi.Branch.{ branch with status = Miss [ filename_p4 ] }
        in
        DCov_multi.Cover.add iid_close_miss branch cover_seed)
      iids_close_miss cover_seed
  in
  config.seed.cover <- cover_seed

let update_close_miss_seedw (config : tw) (filename_wasm : string)
    (iids_close_miss : IIdSet.t) : unit =
  let cover_seed = config.seed.cover in
  let cover_seed =
    IIdSet.fold
      (fun iid_close_miss cover_seed ->
        let branch = DCov_multi.Cover.find iid_close_miss cover_seed in
        let branch =
          DCov_multi.Branch.{ branch with status = Miss [ filename_wasm ] }
        in
        DCov_multi.Cover.add iid_close_miss branch cover_seed)
      iids_close_miss cover_seed
  in
  config.seed.cover <- cover_seed
