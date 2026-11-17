open Lang
open Sl
module Mixfix = Domain.Mixfix
open Util.Source

(* Numeric literals of a specification *)

let rec nums_exp (exp : exp) : Bigint.t list =
  match exp.it with
  | NumE num -> [ Xl.Num.to_int num ]
  | BoolE _ | TextE _ | VarE _ -> []
  | UnE (_, _, exp)
  | UpCastE (_, exp)
  | DownCastE (_, exp)
  | SubE (exp, _)
  | MatchE (exp, _)
  | LenE exp
  | DotE (exp, _)
  | IterE (exp, _) ->
      nums_exp exp
  | BinE (_, _, exp_l, exp_r)
  | CmpE (_, _, exp_l, exp_r)
  | ConsE (exp_l, exp_r)
  | CatE (exp_l, exp_r)
  | MemE (exp_l, exp_r)
  | IdxE (exp_l, exp_r) ->
      nums_exps [ exp_l; exp_r ]
  | SliceE (exp_b, exp_l, exp_h) -> nums_exps [ exp_b; exp_l; exp_h ]
  | UpdE (exp_b, path, exp_f) -> nums_exps [ exp_b; exp_f ] @ nums_path path
  | TupleE exps | ListE exps -> nums_exps exps
  | CaseE notexp -> nums_exps (Mixfix.args notexp)
  | StrE expfields -> nums_exps (List.map snd expfields)
  | OptE exp_opt -> nums_exps (Option.to_list exp_opt)
  | CallE (_, _, args) -> List.concat_map nums_arg args

and nums_exps (exps : exp list) : Bigint.t list = List.concat_map nums_exp exps

and nums_path (path : path) : Bigint.t list =
  match path.it with
  | RootP -> []
  | IdxP (path, exp) -> nums_path path @ nums_exp exp
  | SliceP (path, exp_l, exp_h) -> nums_path path @ nums_exps [ exp_l; exp_h ]
  | DotP (path, _) -> nums_path path

and nums_arg (arg : arg) : Bigint.t list =
  match arg.it with ExpA exp -> nums_exp exp | DefA _ -> []

let rec nums_instr (instr : instr) : Bigint.t list =
  match instr.it with
  | IfI (exp, _, block, _) -> nums_exp exp @ nums_block block
  | HoldI (_, notexp, _, holdcase) ->
      let blocks =
        match holdcase with
        | BothH (block_hold, block_not_hold) -> [ block_hold; block_not_hold ]
        | HoldH (block, _) | NotHoldH (block, _) -> [ block ]
      in
      nums_exps (Mixfix.args notexp) @ List.concat_map nums_block blocks
  | CaseI (exp, cases, _) ->
      nums_exp exp
      @ List.concat_map
          (fun (guard, block) -> nums_guard guard @ nums_block block)
          cases
  | GroupI (_, _, exps, block) -> nums_exps exps @ nums_block block
  | LetI (exp_l, exp_r, _, block) ->
      nums_exps [ exp_l; exp_r ] @ nums_block block
  | RuleI (_, notexp, _, _, block) ->
      nums_exps (Mixfix.args notexp) @ nums_block block
  | ResultI (_, exps) -> nums_exps exps
  | ReturnI exp -> nums_exp exp
  | DebugI (exp, instr) -> nums_exp exp @ nums_instr instr

and nums_guard (guard : guard) : Bigint.t list =
  match guard with
  | BoolG _ | SubG _ | MatchG _ -> []
  | CmpG (_, _, exp) | MemG exp -> nums_exp exp

and nums_block (block : block) : Bigint.t list =
  List.concat_map nums_instr block

let nums_elseblock (elseblock : elseblock option) : Bigint.t list =
  elseblock |> Option.to_list |> List.concat_map nums_block

let nums_def (def : def) : Bigint.t list =
  match def.it with
  | ExternTypD _ | TypD _ | VarD _ | ExternRelD _ | ExternDecD _ | BuiltinDecD _
    ->
      []
  | RelD (_, _, exps, block, elseblock, _) ->
      nums_exps exps @ nums_block block @ nums_elseblock elseblock
  | TableDecD (_, _, _, tablerows, _) ->
      List.concat_map
        (fun (exps, exp, block) -> nums_exps (exp :: exps) @ nums_block block)
        tablerows
  | FuncDecD (_, _, _, _, block, elseblock, _) ->
      nums_block block @ nums_elseblock elseblock

(* Literals and their successors *)

let boundaries (spec : spec) : Bigint.t list =
  spec |> List.concat_map nums_def
  |> List.concat_map (fun n -> [ n; Bigint.(n + one) ])
  |> List.sort_uniq Bigint.compare
