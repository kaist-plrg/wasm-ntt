module Value = Runtime.Value
module Ast = Wasm_interpreter.Ast
module Types = Wasm_interpreter.Types
module Wasm_Value = Wasm_interpreter.Value
module Pack = Wasm_interpreter.Pack
module I8 = Wasm_interpreter.I8
module I32 = Wasm_interpreter.I32
module I64 = Wasm_interpreter.I64
module F32 = Wasm_interpreter.F32
module F64 = Wasm_interpreter.F64
module V128 = Wasm_interpreter.V128

module Unwrap = struct
  let unwrap_list_v = Value.Get.list
  let unwrap_opt_v = Value.Get.opt
  let unwrap_num_v value = Value.Get.num value |> Lang.Xl.Num.to_int
  let unwrap_tuple_v_two value = value |> Value.Get.tuple |> Value.Get.two
  let unwrap_text_v = Value.Get.text
end

let sl_case (value : Value.t) =
  match value.it with
  | CaseV valuecase ->
      Some (Domain.Mixfix.atoms_matrix valuecase, Domain.Mixfix.args valuecase)
  | _ -> None

let sl_to_phrase (f : Value.t -> 'a) (v : Value.t) : 'a Wasm_interpreter.Source.phrase =
  Wasm_interpreter.Source.((f v) @@ no_region)

let sl_to_list (f: Value.t -> 'a) (v: Value.t) : 'a list =
  Unwrap.unwrap_list_v v |> List.map f

let sl_to_opt (f: Value.t -> 'a) (v: Value.t) : 'a option =
  Unwrap.unwrap_opt_v v |> Option.map f

let is_heap_type_tag (tag: string) : bool =
  match tag with
  | "AnyHT" | "NoneHT" | "EqHT" | "I31HT"
  | "StructHT" | "ArrayHT" | "FuncHT" | "NoFuncHT"
  | "ExnHT" | "NoExnHT" | "ExternHT" | "NoExternHT" | "BotHT" -> true
  | _ -> false

let heap_type_of_tag (tag: string) : Types.heaptype =
  match tag with
  | "AnyHT" -> AnyHT
  | "NoneHT" -> NoneHT
  | "EqHT" -> EqHT
  | "I31HT" -> I31HT
  | "StructHT" -> StructHT
  | "ArrayHT" -> ArrayHT
  | "FuncHT" -> FuncHT
  | "NoFuncHT" -> NoFuncHT
  | "ExnHT" -> ExnHT
  | "NoExnHT" -> NoExnHT
  | "ExternHT" -> ExternHT
  | "NoExternHT" -> NoExternHT
  | "BotHT" -> BotHT
  | _ -> failwith "unknown heap type tag"

let sl_to_z_nat (value: Value.t) : Z.t =  Unwrap.unwrap_num_v value |> Bigint.to_zarith_bigint

let sl_to_z_int (value: Value.t) : Z.t = Unwrap.unwrap_num_v value |> Bigint.to_zarith_bigint

let z_to_intN signed unsigned z = if z < Z.zero then signed z else unsigned z

let sl_to_nat (value: Value.t) : int = sl_to_z_nat value |> Z.to_int
let sl_to_nat32 (value: Value.t) : I32.t = sl_to_z_nat value |> z_to_intN Z.to_int32 Z.to_int32_unsigned
let sl_to_nat64 (value: Value.t) : I64.t = sl_to_z_nat value |> z_to_intN Z.to_int64 Z.to_int64_unsigned
let sl_to_u64 (value: Value.t) : I64.t = sl_to_z_nat value |> Z.to_int64_unsigned

let sl_to_u32_int (value: Value.t) : int =
  let z = sl_to_z_nat value in
  ignore (Z.to_int32_unsigned z);
  Z.to_int z

type layout = { width : int; exponent : int; mantissa : int }
let layout32 = { width = 32; exponent = 8; mantissa = 23 }
let layout64 = { width = 64; exponent = 11; mantissa = 52 }

let mask_sign (layout: layout) : Z.t =
  Z.shift_left Z.one (layout.width - 1)

let mask_mag (layout: layout) : Z.t = Z.pred (mask_sign layout)

let mask_mant (layout: layout) : Z.t = Z.(pred (shift_left one layout.mantissa))

let mask_exp (layout: layout) : Z.t = Z.(mask_mag layout - mask_mant layout)
let bias (layout: layout) : Z.t = let em1 = layout.exponent - 1 in Z.((one + one)**em1 - one)

let sl_to_fmagN (layout: layout) (value: Value.t) : Z.t =
  match sl_case value with
  | Some (([{ it = Keyword "SUBNORM"; _ }] :: _), [m]) -> sl_to_z_nat m
  | Some (([{ it = Keyword "NORM"; _ }] :: _), [m; exp]) -> Z.(shift_left (sl_to_z_int exp + bias layout) layout.mantissa + sl_to_z_nat m)
  | Some ([[{ it = Keyword "INF"; _ }]], []) -> mask_exp layout
  | Some (([{ it = Keyword "NAN"; _ }] :: _), [m]) -> Z.(mask_exp layout + sl_to_z_nat m)
  | _ -> failwith "Expected f32mag/f64mag"

let sl_to_floatN (layout: layout) (value: Value.t) : Z.t =
  match sl_case value with
  | Some (([{ it = Keyword "POS"; _ }] :: _), [mag]) -> sl_to_fmagN layout mag
  | Some (([{ it = Keyword "NEG"; _ }] :: _), [mag]) -> Z.(mask_sign layout + sl_to_fmagN layout mag)
  | _ -> failwith "Expected f32/f64"

let sl_to_float32 (value: Value.t) : F32.t =
  sl_to_floatN layout32 value |> Z.to_int32_unsigned |> F32.of_bits

let sl_to_float64 (value: Value.t) : F64.t =
  sl_to_floatN layout64 value |> Z.to_int64_unsigned |> F64.of_bits

let sl_to_idx (value: Value.t) : Ast.idx = sl_to_phrase sl_to_nat32 value

let sl_to_num (value: Value.t) : Wasm_Value.num =
  match sl_case value with
  | Some (([{ it = Keyword "I32"; _ }] :: _), [i32]) ->
    Wasm_Value.I32 (sl_to_nat32 i32)
  | Some (([{ it = Keyword "I64"; _ }] :: _), [i64]) ->
    Wasm_Value.I64 (sl_to_nat64 i64)
  | Some (([{ it = Keyword "F32"; _ }] :: _), [f32]) ->
    Wasm_Value.F32 (sl_to_float32 f32)
  | Some (([{ it = Keyword "F64"; _ }] :: _), [f64]) ->
    Wasm_Value.F64 (sl_to_float64 f64)
  | _ -> failwith "Expected num_"

let sl_to_vec (value: Value.t) : Wasm_Value.vec =
  let e64 = Z.shift_left Z.one 64 in
  match sl_case value with
  | Some (([{ it = Keyword "V128"; _ }] :: _), [v]) ->
    let z = sl_to_z_nat v in
    let low = Z.(erem z e64) |> Z.to_int64_unsigned in
    let high = Z.(shift_right z 64) |> Z.to_int64_unsigned in
    Wasm_Value.V128 (V128.I64x2.of_lanes [ low; high ])
  | _ -> failwith "Expected vec_"

let rec sl_to_final (value: Value.t) : Types.final =
  match sl_case value with
  | Some ([[{ it = Keyword "NoFinal"; _ }]], []) -> NoFinal
  | Some ([[{ it = Keyword "Final"; _ }]], []) -> Final
  | _ -> failwith "Expected final"

and sl_to_typeuse (value: Value.t) : Types.typeuse =
  match sl_case value with
  | Some (([{ it = Keyword "Idx"; _ }] :: _), [ i32 ]) -> Idx (sl_to_nat32 i32)
  | Some (([{ it = Keyword "Rec"; _ }] :: _), [ i32 ]) -> Rec (sl_to_nat32 i32)
  | Some (([{ it = Keyword "Def"; _ }] :: _), [ dt ]) -> Def (sl_to_def_type dt)
  | _ -> failwith "Expected typeuse"

and sl_to_def_type (value: Value.t) : Types.deftype =
  match sl_case value with
  | Some (([{ it = Keyword "DefT"; _ }] :: _), [rt; i32]) -> DefT (sl_to_rec_type rt, sl_to_nat32 i32)
  | _ -> failwith "Expected final"

and sl_to_heap_type (value: Value.t) : Types.heaptype =
  match sl_case value with
  | Some (([{ it = Keyword "UseHT"; _ }] :: _), [value]) -> UseHT (sl_to_typeuse value)
  | Some ([[{ it = Keyword tag; _ }]], []) when is_heap_type_tag tag -> heap_type_of_tag tag
  | _ -> failwith "Expected heaptype"

and sl_to_mut (value: Value.t) : Types.mut =
  match sl_case value with
  | Some ([[{ it = Keyword "Cons"; _ }]], []) -> Cons
  | Some ([[{ it = Keyword "Var"; _ }]], []) -> Var
  | _ -> failwith "Excpected mut"

and sl_to_num_type (value: Value.t) : Types.numtype =
  match sl_case value with
  | Some ([[{ it = Keyword "I32T"; _ }]], []) -> I32T
  | Some ([[{ it = Keyword "I64T"; _ }]], []) -> I64T
  | Some ([[{ it = Keyword "F32T"; _ }]], []) -> F32T
  | Some ([[{ it = Keyword "F64T"; _ }]], []) -> F64T
  | _ -> failwith "Excpected numtype"

and sl_to_null (value: Value.t) : Types.null =
  match sl_case value with
  | Some ([[{ it = Keyword "Null"; _ }]], []) -> Null
  | Some ([[{ it = Keyword "NoNull"; _ }]], []) -> NoNull
  | _ -> failwith "Excpected null"

and sl_to_ref_type (value: Value.t) : Types.reftype =
  match sl_case value with
  | Some ([[]; []; []], [null; ht]) -> (sl_to_null null, sl_to_heap_type ht)
  | _ -> failwith "Excpected reftype"

and sl_to_vec_type (value: Value.t) : Types.vectype =
  match sl_case value with
  | Some ([[{ it = Keyword "V128T"; _ }]], []) -> V128T
  | _ -> failwith "Excpected vectype"

and sl_to_val_type (value: Value.t) : Types.valtype =
  match sl_case value with
  | Some (([{ it = Keyword "NumT"; _ }] :: _), [nt]) -> NumT (sl_to_num_type nt)
  | Some (([{ it = Keyword "RefT"; _ }] :: _), [rt]) -> RefT (sl_to_ref_type rt)
  | Some (([{ it = Keyword "VecT"; _ }] :: _), [vt]) -> VecT (sl_to_vec_type vt)
  | _ -> failwith "Excpected valtype"

and sl_to_pack_type (value: Value.t) : Types.packtype =
  match sl_case value with
  | Some ([[{ it = Keyword "I8T"; _ }]], []) -> I8T
  | Some ([[{ it = Keyword "I16T"; _ }]], []) -> I16T
  | _ -> failwith "Excpected packtype"

and sl_to_pack_size (value: Value.t) : Pack.packsize =
  match sl_case value with
  | Some ([[{ it = Keyword "Pack8"; _ }]], []) -> Pack8
  | Some ([[{ it = Keyword "Pack16"; _ }]], []) -> Pack16
  | Some ([[{ it = Keyword "Pack32"; _ }]], []) -> Pack32
  | Some ([[{ it = Keyword "Pack64"; _ }]], []) -> Pack64
  | _ -> failwith "Excpected packsize"

and sl_to_storage_type (value: Value.t) : Types.storagetype =
  match sl_case value with
  | Some (([{ it = Keyword "ValStorageT"; _ }] :: _), [vt]) -> ValStorageT (sl_to_val_type vt)
  | Some (([{ it = Keyword "PackStorageT"; _ }] :: _), [pt]) -> PackStorageT (sl_to_pack_type pt)
  | _ -> failwith "Excpected storagetype"

and sl_to_field_type (value: Value.t) : Types.fieldtype =
  match sl_case value with
  | Some (([{ it = Keyword "FieldT"; _ }] :: _), [mut; st]) -> FieldT (sl_to_mut mut, sl_to_storage_type st)
  | _ -> failwith "Excpected fieldtype"

and sl_to_result_type (value: Value.t) : Types.resulttype = sl_to_list sl_to_val_type value

and sl_to_comp_type (value: Value.t) : Types.comptype =
  match sl_case value with
  | Some (([{ it = Keyword "StructT"; _ }] :: _), [ftl]) -> StructT (sl_to_list sl_to_field_type ftl)
  | Some (([{ it = Keyword "ArrayT"; _ }] :: _), [ft]) -> ArrayT (sl_to_field_type ft)
  | Some (([{ it = Keyword "FuncT"; _ }] :: _), [rt1; rt2]) -> FuncT (sl_to_result_type rt1, sl_to_result_type rt2)
  | _ -> failwith "Excpected comptype"

and sl_to_sub_type (value: Value.t) : Types.subtype =
  match sl_case value with
  | Some (([{ it = Keyword "SubT"; _ }] :: _), [fin; tul; ct]) -> SubT (sl_to_final fin, sl_to_list sl_to_typeuse tul, sl_to_comp_type ct)
  | _ -> failwith "Excpected subtype"

and sl_to_rec_type (value: Value.t) : Types.rectype =
  match sl_case value with
  | Some (([{ it = Keyword "RecT"; _ }] :: _), [stl]) -> RecT (sl_to_list sl_to_sub_type stl)
  | _ -> failwith "Expected rectype"

and sl_to_int (value: Value.t) : int = sl_to_z_int value |> Z.to_int

and sl_to_void (value: Value.t) : unit =
  match sl_case value with
  | Some ([[{ it = Keyword "VOID"; _ }]], []) -> ()
  | _ -> failwith "Expected void"

and sl_to_select_type_opt (value: Value.t) : Types.valtype list option = sl_to_opt (sl_to_list sl_to_val_type) value

and sl_to_sx (value: Value.t) : Pack.sx =
  match sl_case value with
  | Some ([[{ it = Keyword "S"; _ }]], []) -> S
  | Some ([[{ it = Keyword "U"; _ }]], []) -> U
  | _ -> failwith "Expected sx"

and sl_to_half (value: Value.t) : Ast.V128Op.half =
  match sl_case value with
  | Some ([[{ it = Keyword "Low"; _ }]], []) -> Low
  | Some ([[{ it = Keyword "High"; _ }]], []) -> High
  | _ -> failwith "Expected half"

and sl_to_laneidx (value: Value.t) : Ast.laneidx =
  let z = sl_to_z_nat value in
  if Z.lt z Z.zero || Z.geq z (Z.of_int 256) then failwith "Expected laneidx"
  else I8.of_int_u (Z.to_int z)

and sl_to_pack_shape (value: Value.t) : Pack.packshape =
  match sl_case value with
  | Some ([[{ it = Keyword "Pack8x8"; _ }]], []) -> Pack.Pack8x8
  | Some ([[{ it = Keyword "Pack16x4"; _ }]], []) -> Pack.Pack16x4
  | Some ([[{ it = Keyword "Pack32x2"; _ }]], []) -> Pack.Pack32x2
  | _ -> failwith "Expected packshape"

and sl_to_vext (value: Value.t) : Pack.vext =
  match sl_case value with
  | Some (([{ it = Keyword "ExtLane"; _ }] :: _), [shape; sx]) -> Pack.ExtLane (sl_to_pack_shape shape, sl_to_sx sx)
  | Some ([[{ it = Keyword "ExtSplat"; _ }]], []) -> Pack.ExtSplat
  | Some ([[{ it = Keyword "ExtZero"; _ }]], []) -> Pack.ExtZero
  | _ -> failwith "Expected vext"

and sl_to_initop (value: Value.t) : Ast.initop =
  match sl_case value with
  | Some ([[{ it = Keyword "Explicit"; _ }]], []) -> Explicit
  | Some ([[{ it = Keyword "Implicit"; _ }]], []) -> Implicit
  | _ -> failwith "Expected initop"

and sl_to_externop (value: Value.t) : Ast.externop =
  match sl_case value with
  | Some ([[{ it = Keyword "Internalize"; _ }]], []) -> Internalize
  | Some ([[{ it = Keyword "Externalize"; _ }]], []) -> Externalize
  | _ -> failwith "Expected externop"

and sl_to_block_type (value: Value.t) : Ast.blocktype =
  match sl_case value with
  | Some (([{ it = Keyword "VarBlockType"; _ }] :: _), [idx]) -> VarBlockType (sl_to_idx idx)
  | Some (([{ it = Keyword "ValBlockType"; _ }] :: _), [vt_opt]) -> ValBlockType (sl_to_opt sl_to_val_type vt_opt)
  | _ -> failwith "Expected blocktype"

and sl_to_catch' (value: Value.t) : Ast.catch' =
  match sl_case value with
  | Some (([{ it = Keyword "Catch"; _ }] :: _), [idx1; idx2]) -> Catch (sl_to_idx idx1, sl_to_idx idx2)
  | Some (([{ it = Keyword "CatchRef"; _ }] :: _), [idx1; idx2]) -> CatchRef (sl_to_idx idx1, sl_to_idx idx2)
  | Some (([{ it = Keyword "CatchAll"; _ }] :: _), [idx]) -> CatchAll (sl_to_idx idx)
  | Some (([{ it = Keyword "CatchAllRef"; _ }] :: _), [idx]) -> CatchAllRef (sl_to_idx idx)
  | _ -> failwith "Expected catch"

and sl_to_catch (value: Value.t) : Ast.catch = sl_to_phrase sl_to_catch' value

and sl_to_pack_size_sx (value: Value.t) : Pack.packsize * Pack.sx =
  let sz, sx = Unwrap.unwrap_tuple_v_two value in
  (sl_to_pack_size sz, sl_to_sx sx)

and sl_to_pack_size_vext (value: Value.t) : Pack.packsize * Pack.vext =
  let sz, vext = Unwrap.unwrap_tuple_v_two value in
  (sl_to_pack_size sz, sl_to_vext vext)

and sl_to_loadop (value: Value.t) : Ast.loadop =
  match value.it with
  | StructV valuefields ->
    let _atoms, values = List.split valuefields in
    (match values with
    | [ty; align; offset; pack] -> { ty = sl_to_num_type ty; align = sl_to_u32_int align; offset = sl_to_u64 offset; pack = sl_to_opt sl_to_pack_size_sx pack }
    | _ -> failwith "Expected loadop_ with 4 fields")
  | _ -> failwith "Expected loadop_"

and sl_to_storeop (value: Value.t) : Ast.storeop =
  match value.it with
  | StructV valuefields ->
    let _atoms, values = List.split valuefields in
    (match values with
    | [ty; align; offset; pack] -> { ty = sl_to_num_type ty; align = sl_to_u32_int align; offset = sl_to_u64 offset; pack = sl_to_opt sl_to_pack_size pack }
    | _ -> failwith "Expected storeop_ with 4 fields")
  | _ -> failwith "Expected storeop_"

and sl_to_vec_loadop (value: Value.t) : Ast.vloadop =
  match value.it with
  | StructV valuefields ->
    let _atoms, values = List.split valuefields in
    (match values with
    | [ty; align; offset; pack] -> { ty = sl_to_vec_type ty; align = sl_to_u32_int align; offset = sl_to_u64 offset; pack = sl_to_opt sl_to_pack_size_vext pack }
    | _ -> failwith "Expected vloadop_ with 4 fields")
  | _ -> failwith "Expected vloadop_"

and sl_to_vec_storeop (value: Value.t) : Ast.vstoreop =
  match value.it with
  | StructV valuefields ->
    let _atoms, values = List.split valuefields in
    (match values with
    | [ty; align; offset; pack] -> sl_to_void pack; { ty = sl_to_vec_type ty; align = sl_to_u32_int align; offset = sl_to_u64 offset; pack = () }
    | _ -> failwith "Expected vstoreop_ with 4 fields")
  | _ -> failwith "Expected vstoreop_"

and sl_to_vec_laneop (value: Value.t) : Ast.vlaneop =
  match value.it with
  | StructV valuefields ->
    let _atoms, values = List.split valuefields in
    (match values with
    | [ty; align; offset; pack] -> { ty = sl_to_vec_type ty; align = sl_to_u32_int align; offset = sl_to_u64 offset; pack = sl_to_pack_size pack }
    | _ -> failwith "Expected vlaneop_ with 4 fields")
  | _ -> failwith "Expected vlaneop_"

and sl_to_op : type a b. (Value.t -> a) -> (Value.t -> b) -> Value.t -> (a, a, b, b) Wasm_Value.op =
  fun f_int f_float value ->
    match sl_case value with
    | Some (([{ it = Keyword "I32"; _ }] :: _), [op]) -> Wasm_Value.I32 (f_int op)
    | Some (([{ it = Keyword "I64"; _ }] :: _), [op]) -> Wasm_Value.I64 (f_int op)
    | Some (([{ it = Keyword "F32"; _ }] :: _), [op]) -> Wasm_Value.F32 (f_float op)
    | Some (([{ it = Keyword "F64"; _ }] :: _), [op]) -> Wasm_Value.F64 (f_float op)
    | _ -> failwith "Expected op"

and sl_to_int_unop (value: Value.t) : Ast.IntOp.unop =
  match sl_case value with
  | Some ([[{ it = Keyword "Clz"; _ }]], []) -> Clz
  | Some ([[{ it = Keyword "Ctz"; _ }]], []) -> Ctz
  | Some ([[{ it = Keyword "Popcnt"; _ }]], []) -> Popcnt
  | Some (([{ it = Keyword "ExtendS"; _ }] :: _), [sz]) -> ExtendS (sl_to_pack_size sz)
  | _ -> failwith "Expected iunop"

and sl_to_float_unop (value: Value.t) : Ast.FloatOp.unop =
  match sl_case value with
  | Some ([[{ it = Keyword "Neg"; _ }]], []) -> Neg
  | Some ([[{ it = Keyword "Abs"; _ }]], []) -> Abs
  | Some ([[{ it = Keyword "Ceil"; _ }]], []) -> Ceil
  | Some ([[{ it = Keyword "Floor"; _ }]], []) -> Floor
  | Some ([[{ it = Keyword "Trunc"; _ }]], []) -> Trunc
  | Some ([[{ it = Keyword "Nearest"; _ }]], []) -> Nearest
  | Some ([[{ it = Keyword "Sqrt"; _ }]], []) -> Sqrt
  | _ -> failwith "Expected funop"

and sl_to_unop (value: Value.t) : Ast.unop = sl_to_op sl_to_int_unop sl_to_float_unop value

and sl_to_int_binop (value: Value.t) : Ast.IntOp.binop =
  match sl_case value with
  | Some ([[{ it = Keyword "IAdd"; _ }]], []) -> Add
  | Some ([[{ it = Keyword "ISub"; _ }]], []) -> Sub
  | Some ([[{ it = Keyword "IMul"; _ }]], []) -> Mul
  | Some (([{ it = Keyword "IDiv"; _ }] :: _), [sx]) -> Div (sl_to_sx sx)
  | Some (([{ it = Keyword "IRem"; _ }] :: _), [sx]) -> Rem (sl_to_sx sx)
  | Some ([[{ it = Keyword "IAnd"; _ }]], []) -> And
  | Some ([[{ it = Keyword "IOr"; _ }]], []) -> Or
  | Some ([[{ it = Keyword "IXor"; _ }]], []) -> Xor
  | Some ([[{ it = Keyword "IShl"; _ }]], []) -> Shl
  | Some (([{ it = Keyword "IShr"; _ }] :: _), [sx]) -> Shr (sl_to_sx sx)
  | Some ([[{ it = Keyword "IRotl"; _ }]], []) -> Rotl
  | Some ([[{ it = Keyword "IRotr"; _ }]], []) -> Rotr
  | _ -> failwith "Expected ibinop"

and sl_to_float_binop (value: Value.t) : Ast.FloatOp.binop =
  match sl_case value with
  | Some ([[{ it = Keyword "FAdd"; _ }]], []) -> Add
  | Some ([[{ it = Keyword "FSub"; _ }]], []) -> Sub
  | Some ([[{ it = Keyword "FMul"; _ }]], []) -> Mul
  | Some ([[{ it = Keyword "FDiv"; _ }]], []) -> Div
  | Some ([[{ it = Keyword "FMin"; _ }]], []) -> Min
  | Some ([[{ it = Keyword "FMax"; _ }]], []) -> Max
  | Some ([[{ it = Keyword "FCopysign"; _ }]], []) -> CopySign
  | _ -> failwith "Expected fbinop"

and sl_to_binop (value: Value.t) : Ast.binop = sl_to_op sl_to_int_binop sl_to_float_binop value

and sl_to_int_testop (value: Value.t) : Ast.IntOp.testop =
  match sl_case value with
  | Some ([[{ it = Keyword "Eqz"; _ }]], []) -> Eqz
  | _ -> failwith "Expected itestop"

and sl_to_testop (value: Value.t) : Ast.testop =
  match sl_case value with
  | Some (([{ it = Keyword "I32"; _ }] :: _), [op]) -> Wasm_Value.I32 (sl_to_int_testop op)
  | Some (([{ it = Keyword "I64"; _ }] :: _), [op]) -> Wasm_Value.I64 (sl_to_int_testop op)
  | _ -> failwith "Expected testop"

and sl_to_int_relop (value: Value.t) : Ast.IntOp.relop =
  match sl_case value with
  | Some ([[{ it = Keyword "Eq"; _ }]], []) -> Eq
  | Some ([[{ it = Keyword "Ne"; _ }]], []) -> Ne
  | Some (([{ it = Keyword "Lt"; _ }] :: _), [sx]) -> Lt (sl_to_sx sx)
  | Some (([{ it = Keyword "Gt"; _ }] :: _), [sx]) -> Gt (sl_to_sx sx)
  | Some (([{ it = Keyword "Le"; _ }] :: _), [sx]) -> Le (sl_to_sx sx)
  | Some (([{ it = Keyword "Ge"; _ }] :: _), [sx]) -> Ge (sl_to_sx sx)
  | _ -> failwith "Expected irelop"

and sl_to_float_relop (value: Value.t) : Ast.FloatOp.relop =
  match sl_case value with
  | Some ([[{ it = Keyword "Eq"; _ }]], []) -> Eq
  | Some ([[{ it = Keyword "Ne"; _ }]], []) -> Ne
  | Some ([[{ it = Keyword "Lt"; _ }]], []) -> Lt
  | Some ([[{ it = Keyword "Gt"; _ }]], []) -> Gt
  | Some ([[{ it = Keyword "Le"; _ }]], []) -> Le
  | Some ([[{ it = Keyword "Ge"; _ }]], []) -> Ge
  | _ -> failwith "Expected frelop"

and sl_to_relop (value: Value.t) : Ast.relop = sl_to_op sl_to_int_relop sl_to_float_relop value

and sl_to_int_cvtop (value: Value.t) : Ast.IntOp.cvtop =
  match sl_case value with
  | Some (([{ it = Keyword "ExtendI32"; _ }] :: _), [sx]) -> ExtendI32 (sl_to_sx sx)
  | Some ([[{ it = Keyword "WrapI64"; _ }]], []) -> WrapI64
  | Some (([{ it = Keyword "TruncF32"; _ }] :: _), [sx]) -> TruncF32 (sl_to_sx sx)
  | Some (([{ it = Keyword "TruncF64"; _ }] :: _), [sx]) -> TruncF64 (sl_to_sx sx)
  | Some (([{ it = Keyword "TruncSatF32"; _ }] :: _), [sx]) -> TruncSatF32 (sl_to_sx sx)
  | Some (([{ it = Keyword "TruncSatF64"; _ }] :: _), [sx]) -> TruncSatF64 (sl_to_sx sx)
  | Some ([[{ it = Keyword "ReinterpretFloat"; _ }]], []) -> ReinterpretFloat
  | _ -> failwith "Expected icvtop"

and sl_to_float_cvtop (value: Value.t) : Ast.FloatOp.cvtop =
  match sl_case value with
  | Some (([{ it = Keyword "ConvertI32"; _ }] :: _), [sx]) -> ConvertI32 (sl_to_sx sx)
  | Some (([{ it = Keyword "ConvertI64"; _ }] :: _), [sx]) -> ConvertI64 (sl_to_sx sx)
  | Some ([[{ it = Keyword "PromoteF32"; _ }]], []) -> PromoteF32
  | Some ([[{ it = Keyword "DemoteF64"; _ }]], []) -> DemoteF64
  | Some ([[{ it = Keyword "ReinterpretInt"; _ }]], []) -> ReinterpretInt
  | _ -> failwith "Expected fcvtop"

and sl_to_cvtop (value: Value.t) : Ast.cvtop = sl_to_op sl_to_int_cvtop sl_to_float_cvtop value

and sl_to_vop : type a b. (Value.t -> a) -> (Value.t -> b) -> Value.t -> ((a, a, a, a, b, b) V128.laneop) Wasm_Value.vecop =
  fun f_int f_float value ->
    match sl_case value with
    | Some (([{ it = Keyword "V128"; _ }] :: _), [vop]) ->
      (match sl_case vop with
      | Some (([{ it = Keyword "I8x16"; _ }] :: _), [op]) -> Wasm_Value.V128 (V128.I8x16 (f_int op))
      | Some (([{ it = Keyword "I16x8"; _ }] :: _), [op]) -> Wasm_Value.V128 (V128.I16x8 (f_int op))
      | Some (([{ it = Keyword "I32x4"; _ }] :: _), [op]) -> Wasm_Value.V128 (V128.I32x4 (f_int op))
      | Some (([{ it = Keyword "I64x2"; _ }] :: _), [op]) -> Wasm_Value.V128 (V128.I64x2 (f_int op))
      | Some (([{ it = Keyword "F32x4"; _ }] :: _), [op]) -> Wasm_Value.V128 (V128.F32x4 (f_float op))
      | Some (([{ it = Keyword "F64x2"; _ }] :: _), [op]) -> Wasm_Value.V128 (V128.F64x2 (f_float op))
      | _ -> failwith "Expected vop lane")
    | _ -> failwith "Expected vop"

and sl_to_int_vtestop (value: Value.t) : Ast.V128Op.itestop =
  match sl_case value with
  | Some ([[{ it = Keyword "AllTrue"; _ }]], []) -> AllTrue
  | _ -> failwith "Expected vitestop"

and sl_to_vtestop (value: Value.t) : Ast.vtestop = sl_to_vop sl_to_int_vtestop (fun _ -> failwith "Expected integer vtestop lane") value

and sl_to_int_vrelop (value: Value.t) : Ast.V128Op.irelop =
  match sl_case value with
  | Some ([[{ it = Keyword "Eq"; _ }]], []) -> Eq
  | Some ([[{ it = Keyword "Ne"; _ }]], []) -> Ne
  | Some (([{ it = Keyword "Lt"; _ }] :: _), [sx]) -> Lt (sl_to_sx sx)
  | Some (([{ it = Keyword "Le"; _ }] :: _), [sx]) -> Le (sl_to_sx sx)
  | Some (([{ it = Keyword "Gt"; _ }] :: _), [sx]) -> Gt (sl_to_sx sx)
  | Some (([{ it = Keyword "Ge"; _ }] :: _), [sx]) -> Ge (sl_to_sx sx)
  | _ -> failwith "Expected virelop"

and sl_to_float_vrelop (value: Value.t) : Ast.V128Op.frelop =
  match sl_case value with
  | Some ([[{ it = Keyword "Eq"; _ }]], []) -> Eq
  | Some ([[{ it = Keyword "Ne"; _ }]], []) -> Ne
  | Some ([[{ it = Keyword "Lt"; _ }]], []) -> Lt
  | Some ([[{ it = Keyword "Le"; _ }]], []) -> Le
  | Some ([[{ it = Keyword "Gt"; _ }]], []) -> Gt
  | Some ([[{ it = Keyword "Ge"; _ }]], []) -> Ge
  | _ -> failwith "Expected vfrelop"

and sl_to_vrelop (value: Value.t) : Ast.vrelop = sl_to_vop sl_to_int_vrelop sl_to_float_vrelop value

and sl_to_int_vunop (value: Value.t) : Ast.V128Op.iunop =
  match sl_case value with
  | Some ([[{ it = Keyword "Abs"; _ }]], []) -> Abs
  | Some ([[{ it = Keyword "Neg"; _ }]], []) -> Neg
  | Some ([[{ it = Keyword "Popcnt"; _ }]], []) -> Popcnt
  | _ -> failwith "Expected viunop"

and sl_to_float_vunop (value: Value.t) : Ast.V128Op.funop =
  match sl_case value with
  | Some ([[{ it = Keyword "Abs"; _ }]], []) -> Abs
  | Some ([[{ it = Keyword "Neg"; _ }]], []) -> Neg
  | Some ([[{ it = Keyword "Sqrt"; _ }]], []) -> Sqrt
  | Some ([[{ it = Keyword "Ceil"; _ }]], []) -> Ceil
  | Some ([[{ it = Keyword "Floor"; _ }]], []) -> Floor
  | Some ([[{ it = Keyword "Trunc"; _ }]], []) -> Trunc
  | Some ([[{ it = Keyword "Nearest"; _ }]], []) -> Nearest
  | _ -> failwith "Expected vfunop"

and sl_to_vunop (value: Value.t) : Ast.vunop = sl_to_vop sl_to_int_vunop sl_to_float_vunop value

and sl_to_int_vbinop (value: Value.t) : Ast.V128Op.ibinop =
  match sl_case value with
  | Some ([[{ it = Keyword "Add"; _ }]], []) -> Add
  | Some ([[{ it = Keyword "Sub"; _ }]], []) -> Sub
  | Some ([[{ it = Keyword "Mul"; _ }]], []) -> Mul
  | Some (([{ it = Keyword "Min"; _ }] :: _), [sx]) -> Min (sl_to_sx sx)
  | Some (([{ it = Keyword "Max"; _ }] :: _), [sx]) -> Max (sl_to_sx sx)
  | Some ([[{ it = Keyword "AvgrU"; _ }]], []) -> AvgrU
  | Some (([{ it = Keyword "AddSat"; _ }] :: _), [sx]) -> AddSat (sl_to_sx sx)
  | Some (([{ it = Keyword "SubSat"; _ }] :: _), [sx]) -> SubSat (sl_to_sx sx)
  | Some ([[{ it = Keyword "DotS"; _ }]], []) -> DotS
  | Some ([[{ it = Keyword "Q15MulRSatS"; _ }]], []) -> Q15MulRSatS
  | Some (([{ it = Keyword "ExtMul"; _ }] :: _), [half; sx]) -> ExtMul (sl_to_half half, sl_to_sx sx)
  | Some ([[{ it = Keyword "Swizzle"; _ }]], []) -> Swizzle
  | Some (([{ it = Keyword "Shuffle"; _ }] :: _), [l]) -> Shuffle (sl_to_list sl_to_laneidx l)
  | Some (([{ it = Keyword "Narrow"; _ }] :: _), [sx]) -> Narrow (sl_to_sx sx)
  | Some ([[{ it = Keyword "RelaxedSwizzle"; _ }]], []) -> RelaxedSwizzle
  | Some ([[{ it = Keyword "RelaxedQ15MulRS"; _ }]], []) -> RelaxedQ15MulRS
  | Some ([[{ it = Keyword "RelaxedDot"; _ }]], []) -> RelaxedDot
  | _ -> failwith "Expected vibinop"

and sl_to_float_vbinop (value: Value.t) : Ast.V128Op.fbinop =
  match sl_case value with
  | Some ([[{ it = Keyword "Add"; _ }]], []) -> Add
  | Some ([[{ it = Keyword "Sub"; _ }]], []) -> Sub
  | Some ([[{ it = Keyword "Mul"; _ }]], []) -> Mul
  | Some ([[{ it = Keyword "Div"; _ }]], []) -> Div
  | Some ([[{ it = Keyword "Min"; _ }]], []) -> Min
  | Some ([[{ it = Keyword "Max"; _ }]], []) -> Max
  | Some ([[{ it = Keyword "Pmin"; _ }]], []) -> Pmin
  | Some ([[{ it = Keyword "Pmax"; _ }]], []) -> Pmax
  | Some ([[{ it = Keyword "RelaxedMin"; _ }]], []) -> RelaxedMin
  | Some ([[{ it = Keyword "RelaxedMax"; _ }]], []) -> RelaxedMax
  | _ -> failwith "Expected vfbinop"

and sl_to_vbinop (value: Value.t) : Ast.vbinop = sl_to_vop sl_to_int_vbinop sl_to_float_vbinop value

and sl_to_int_vternop (value: Value.t) : Ast.V128Op.iternop =
  match sl_case value with
  | Some ([[{ it = Keyword "RelaxedLaneselect"; _ }]], []) -> RelaxedLaneselect
  | Some ([[{ it = Keyword "RelaxedDotAddS"; _ }]], []) -> RelaxedDotAddS
  | _ -> failwith "Expected viternop"

and sl_to_float_vternop (value: Value.t) : Ast.V128Op.fternop =
  match sl_case value with
  | Some ([[{ it = Keyword "RelaxedMadd"; _ }]], []) -> RelaxedMadd
  | Some ([[{ it = Keyword "RelaxedNmadd"; _ }]], []) -> RelaxedNmadd
  | _ -> failwith "Expected vfternop"

and sl_to_vternop (value: Value.t) : Ast.vternop = sl_to_vop sl_to_int_vternop sl_to_float_vternop value

and sl_to_int_vcvtop (value: Value.t) : Ast.V128Op.icvtop =
  match sl_case value with
  | Some (([{ it = Keyword "Extend"; _ }] :: _), [half; sx]) -> Extend (sl_to_half half, sl_to_sx sx)
  | Some (([{ it = Keyword "ExtAddPairwise"; _ }] :: _), [sx]) -> ExtAddPairwise (sl_to_sx sx)
  | Some (([{ it = Keyword "TruncSatF32x4"; _ }] :: _), [sx]) -> TruncSatF32x4 (sl_to_sx sx)
  | Some (([{ it = Keyword "TruncSatZeroF64x2"; _ }] :: _), [sx]) -> TruncSatZeroF64x2 (sl_to_sx sx)
  | Some (([{ it = Keyword "RelaxedTruncF32x4"; _ }] :: _), [sx]) -> RelaxedTruncF32x4 (sl_to_sx sx)
  | Some (([{ it = Keyword "RelaxedTruncZeroF64x2"; _ }] :: _), [sx]) -> RelaxedTruncZeroF64x2 (sl_to_sx sx)
  | _ -> failwith "Expected vicvtop"

and sl_to_float_vcvtop (value: Value.t) : Ast.V128Op.fcvtop =
  match sl_case value with
  | Some ([[{ it = Keyword "DemoteZeroF64x2"; _ }]], []) -> DemoteZeroF64x2
  | Some ([[{ it = Keyword "PromoteLowF32x4"; _ }]], []) -> PromoteLowF32x4
  | Some (([{ it = Keyword "ConvertI32x4"; _ }] :: _), [sx]) -> ConvertI32x4 (sl_to_sx sx)
  | _ -> failwith "Expected vfcvtop"

and sl_to_vcvtop (value: Value.t) : Ast.vcvtop = sl_to_vop sl_to_int_vcvtop sl_to_float_vcvtop value

and sl_to_int_vshiftop (value: Value.t) : Ast.V128Op.ishiftop =
  match sl_case value with
  | Some ([[{ it = Keyword "Shl"; _ }]], []) -> Shl
  | Some (([{ it = Keyword "Shr"; _ }] :: _), [sx]) -> Shr (sl_to_sx sx)
  | _ -> failwith "Expected vishiftop"

and sl_to_vshiftop (value: Value.t) : Ast.vshiftop = sl_to_vop sl_to_int_vshiftop (fun _ -> failwith "Expected integer vshiftop lane") value

and sl_to_int_vbitmaskop (value: Value.t) : Ast.V128Op.ibitmaskop =
  match sl_case value with
  | Some ([[{ it = Keyword "Bitmask"; _ }]], []) -> Bitmask
  | _ -> failwith "Expected vibitmaskop"

and sl_to_vbitmaskop (value: Value.t) : Ast.vbitmaskop = sl_to_vop sl_to_int_vbitmaskop (fun _ -> failwith "Expected integer vbitmaskop lane") value

and sl_to_vvtestop (value: Value.t) : Ast.vvtestop =
  match sl_case value with
  | Some (([{ it = Keyword "V128"; _ }] :: _), [op]) ->
    (match sl_case op with
    | Some ([[{ it = Keyword "AnyTrue"; _ }]], []) -> Wasm_Value.V128 AnyTrue
    | _ -> failwith "Expected vvtestop")
  | _ -> failwith "Expected vvtestop_"

and sl_to_vvunop (value: Value.t) : Ast.vvunop =
  match sl_case value with
  | Some (([{ it = Keyword "V128"; _ }] :: _), [op]) ->
    (match sl_case op with
    | Some ([[{ it = Keyword "Not"; _ }]], []) -> Wasm_Value.V128 Not
    | _ -> failwith "Expected vvunop")
  | _ -> failwith "Expected vvunop_"

and sl_to_vvbinop (value: Value.t) : Ast.vvbinop =
  match sl_case value with
  | Some (([{ it = Keyword "V128"; _ }] :: _), [op]) ->
    (match sl_case op with
    | Some ([[{ it = Keyword "And"; _ }]], []) -> Wasm_Value.V128 And
    | Some ([[{ it = Keyword "Or"; _ }]], []) -> Wasm_Value.V128 Or
    | Some ([[{ it = Keyword "Xor"; _ }]], []) -> Wasm_Value.V128 Xor
    | Some ([[{ it = Keyword "AndNot"; _ }]], []) -> Wasm_Value.V128 AndNot
    | _ -> failwith "Expected vvbinop")
  | _ -> failwith "Expected vvbinop_"

and sl_to_vvternop (value: Value.t) : Ast.vvternop =
  match sl_case value with
  | Some (([{ it = Keyword "V128"; _ }] :: _), [op]) ->
    (match sl_case op with
    | Some ([[{ it = Keyword "Bitselect"; _ }]], []) -> Wasm_Value.V128 Bitselect
    | _ -> failwith "Expected vvternop")
  | _ -> failwith "Expected vvternop_"

and sl_to_vnsplatop (value: Value.t) : Ast.V128Op.nsplatop =
  match sl_case value with
  | Some ([[{ it = Keyword "Splat"; _ }]], []) -> Splat
  | _ -> failwith "Expected vnsplatop"

and sl_to_vsplatop (value: Value.t) : Ast.vsplatop = sl_to_vop sl_to_vnsplatop sl_to_vnsplatop value

and sl_to_vnextractop (value: Value.t) : Pack.sx Ast.V128Op.nextractop =
  match sl_case value with
  | Some (([{ it = Keyword "Extract"; _ }] :: _), [tuple]) ->
    let i, sx = Unwrap.unwrap_tuple_v_two tuple in
    Extract (sl_to_laneidx i, sl_to_sx sx)
  | _ -> failwith "Expected int vnextractop"

and sl_to_vnextractop' (value: Value.t) : unit Ast.V128Op.nextractop =
  match sl_case value with
  | Some (([{ it = Keyword "Extract"; _ }] :: _), [tuple]) ->
    let i, void = Unwrap.unwrap_tuple_v_two tuple in
    sl_to_void void;
    Extract (sl_to_laneidx i, ())
  | _ -> failwith "Expected float vnextractop"

and sl_to_vextractop (value: Value.t) : Ast.vextractop =
  match sl_case value with
  | Some (([{ it = Keyword "V128"; _ }] :: _), [vop]) ->
    (match sl_case vop with
    | Some (([{ it = Keyword "I8x16"; _ }] :: _), [op]) -> Wasm_Value.V128 (V128.I8x16 (sl_to_vnextractop op))
    | Some (([{ it = Keyword "I16x8"; _ }] :: _), [op]) -> Wasm_Value.V128 (V128.I16x8 (sl_to_vnextractop op))
    | Some (([{ it = Keyword "I32x4"; _ }] :: _), [op]) -> Wasm_Value.V128 (V128.I32x4 (sl_to_vnextractop' op))
    | Some (([{ it = Keyword "I64x2"; _ }] :: _), [op]) -> Wasm_Value.V128 (V128.I64x2 (sl_to_vnextractop' op))
    | Some (([{ it = Keyword "F32x4"; _ }] :: _), [op]) -> Wasm_Value.V128 (V128.F32x4 (sl_to_vnextractop' op))
    | Some (([{ it = Keyword "F64x2"; _ }] :: _), [op]) -> Wasm_Value.V128 (V128.F64x2 (sl_to_vnextractop' op))
    | _ -> failwith "Expected vextractop lane")
  | _ -> failwith "Expected vextractop_"

and sl_to_vnreplaceop (value: Value.t) : Ast.V128Op.nreplaceop =
  match sl_case value with
  | Some (([{ it = Keyword "Replace"; _ }] :: _), [i]) -> Replace (sl_to_laneidx i)
  | _ -> failwith "Expected vnreplaceop"

and sl_to_vreplaceop (value: Value.t) : Ast.vreplaceop = sl_to_vop sl_to_vnreplaceop sl_to_vnreplaceop value

and sl_to_instr' (value: Value.t) : Ast.instr' =
  match sl_case value with
  | Some ([[{ it = Keyword "UNREACHABLE"; _ }]], []) -> Unreachable
  | Some ([[{ it = Keyword "NOP"; _ }]], []) -> Nop
  | Some ([[{ it = Keyword "DROP"; _ }]], []) -> Drop
  | Some (([{ it = Keyword "SELECT"; _ }] :: _), [vt_opt]) -> Select (sl_to_select_type_opt vt_opt)
  | Some (([{ it = Keyword "BLOCK"; _ }] :: _), [bt; instrs]) -> Block (sl_to_block_type bt, sl_to_list sl_to_instr instrs)
  | Some (([{ it = Keyword "LOOP"; _ }] :: _), [bt; instrs]) -> Loop (sl_to_block_type bt, sl_to_list sl_to_instr instrs)
  | Some ([[{ it = Keyword "IF"; _ }]; _; [{ it = Keyword "ELSE"; _ }]; _], [bt; instrs1; instrs2]) -> If (sl_to_block_type bt, sl_to_list sl_to_instr instrs1, sl_to_list sl_to_instr instrs2)
  | Some (([{ it = Keyword "BR"; _ }] :: _), [idx]) -> Br (sl_to_idx idx)
  | Some (([{ it = Keyword "BR_IF"; _ }] :: _), [idx]) -> BrIf (sl_to_idx idx)
  | Some (([{ it = Keyword "BR_TABLE"; _ }] :: _), [idxl; idx]) -> BrTable (sl_to_list sl_to_idx idxl, sl_to_idx idx)
  | Some (([{ it = Keyword "BR_ON_NULL"; _ }] :: _), [idx]) -> BrOnNull (sl_to_idx idx)
  | Some (([{ it = Keyword "BR_ON_NON_NULL"; _ }] :: _), [idx]) -> BrOnNonNull (sl_to_idx idx)
  | Some (([{ it = Keyword "BR_ON_CAST"; _ }] :: _), [idx; rt1; rt2]) -> BrOnCast (sl_to_idx idx, sl_to_ref_type rt1, sl_to_ref_type rt2)
  | Some (([{ it = Keyword "BR_ON_CAST_FAIL"; _ }] :: _), [idx; rt1; rt2]) -> BrOnCastFail (sl_to_idx idx, sl_to_ref_type rt1, sl_to_ref_type rt2)
  | Some ([[{ it = Keyword "RETURN"; _ }]], []) -> Return
  | Some (([{ it = Keyword "CALL"; _ }] :: _), [idx]) -> Call (sl_to_idx idx)
  | Some (([{ it = Keyword "CALL_REF"; _ }] :: _), [idx]) -> CallRef (sl_to_idx idx)
  | Some (([{ it = Keyword "CALL_INDIRECT"; _ }] :: _), [idx1; idx2]) -> CallIndirect (sl_to_idx idx1, sl_to_idx idx2)
  | Some (([{ it = Keyword "RETURN_CALL"; _ }] :: _), [idx]) -> ReturnCall (sl_to_idx idx)
  | Some (([{ it = Keyword "RETURN_CALL_REF"; _ }] :: _), [idx]) -> ReturnCallRef (sl_to_idx idx)
  | Some (([{ it = Keyword "RETURN_CALL_INDIRECT"; _ }] :: _), [idx1; idx2]) -> ReturnCallIndirect (sl_to_idx idx1, sl_to_idx idx2)
  | Some (([{ it = Keyword "THROW"; _ }] :: _), [idx]) -> Throw (sl_to_idx idx)
  | Some ([[{ it = Keyword "THROW_REF"; _ }]], []) -> ThrowRef
  | Some (([{ it = Keyword "TRY_TABLE"; _ }] :: _), [bt; catches; instrs]) -> TryTable (sl_to_block_type bt, sl_to_list sl_to_catch catches, sl_to_list sl_to_instr instrs)
  | Some (([{ it = Keyword "LOCAL.GET"; _ }] :: _), [idx]) -> LocalGet (sl_to_idx idx)
  | Some (([{ it = Keyword "LOCAL.SET"; _ }] :: _), [idx]) -> LocalSet (sl_to_idx idx)
  | Some (([{ it = Keyword "LOCAL.TEE"; _ }] :: _), [idx]) -> LocalTee (sl_to_idx idx)
  | Some (([{ it = Keyword "GLOBAL.GET"; _ }] :: _), [idx]) -> GlobalGet (sl_to_idx idx)
  | Some (([{ it = Keyword "GLOBAL.SET"; _ }] :: _), [idx]) -> GlobalSet (sl_to_idx idx)
  | Some (([{ it = Keyword "TABLE.GET"; _ }] :: _), [idx]) -> TableGet (sl_to_idx idx)
  | Some (([{ it = Keyword "TABLE.SET"; _ }] :: _), [idx]) -> TableSet (sl_to_idx idx)
  | Some (([{ it = Keyword "TABLE.SIZE"; _ }] :: _), [idx]) -> TableSize (sl_to_idx idx)
  | Some (([{ it = Keyword "TABLE.GROW"; _ }] :: _), [idx]) -> TableGrow (sl_to_idx idx)
  | Some (([{ it = Keyword "TABLE.FILL"; _ }] :: _), [idx]) -> TableFill (sl_to_idx idx)
  | Some (([{ it = Keyword "TABLE.COPY"; _ }] :: _), [idx1; idx2]) -> TableCopy (sl_to_idx idx1, sl_to_idx idx2)
  | Some (([{ it = Keyword "TABLE.INIT"; _ }] :: _), [idx1; idx2]) -> TableInit (sl_to_idx idx1, sl_to_idx idx2)
  | Some (([{ it = Keyword "ELEM.DROP"; _ }] :: _), [idx]) -> ElemDrop (sl_to_idx idx)
  | Some (([{ it = Keyword "LOAD"; _ }] :: _), [idx; op]) -> Load (sl_to_idx idx, sl_to_loadop op)
  | Some (([{ it = Keyword "STORE"; _ }] :: _), [idx; op]) -> Store (sl_to_idx idx, sl_to_storeop op)
  | Some (([{ it = Keyword "VEC.LOAD"; _ }] :: _), [idx; op]) -> VecLoad (sl_to_idx idx, sl_to_vec_loadop op)
  | Some (([{ it = Keyword "VEC.STORE"; _ }] :: _), [idx; op]) -> VecStore (sl_to_idx idx, sl_to_vec_storeop op)
  | Some (([{ it = Keyword "VEC.LOAD_LANE"; _ }] :: _), [idx; op; i]) -> VecLoadLane (sl_to_idx idx, sl_to_vec_laneop op, sl_to_laneidx i)
  | Some (([{ it = Keyword "VEC.STORE_LANE"; _ }] :: _), [idx; op; i]) -> VecStoreLane (sl_to_idx idx, sl_to_vec_laneop op, sl_to_laneidx i)
  | Some (([{ it = Keyword "MEMORY.SIZE"; _ }] :: _), [idx]) -> MemorySize (sl_to_idx idx)
  | Some (([{ it = Keyword "MEMORY.GROW"; _ }] :: _), [idx]) -> MemoryGrow (sl_to_idx idx)
  | Some (([{ it = Keyword "MEMORY.FILL"; _ }] :: _), [idx]) -> MemoryFill (sl_to_idx idx)
  | Some (([{ it = Keyword "MEMORY.COPY"; _ }] :: _), [idx1; idx2]) -> MemoryCopy (sl_to_idx idx1, sl_to_idx idx2)
  | Some (([{ it = Keyword "MEMORY.INIT"; _ }] :: _), [idx1; idx2]) -> MemoryInit (sl_to_idx idx1, sl_to_idx idx2)
  | Some (([{ it = Keyword "DATA.DROP"; _ }] :: _), [idx]) -> DataDrop (sl_to_idx idx)
  | Some (([{ it = Keyword "REF.NULL"; _ }] :: _), [ht]) -> RefNull (sl_to_heap_type ht)
  | Some (([{ it = Keyword "REF.FUNC"; _ }] :: _), [idx]) -> RefFunc (sl_to_idx idx)
  | Some ([[{ it = Keyword "REF.IS_NULL"; _ }]], []) -> RefIsNull
  | Some ([[{ it = Keyword "REF.AS_NON_NULL"; _ }]], []) -> RefAsNonNull
  | Some (([{ it = Keyword "REF.TEST"; _ }] :: _), [rt]) -> RefTest (sl_to_ref_type rt)
  | Some (([{ it = Keyword "REF.CAST"; _ }] :: _), [rt]) -> RefCast (sl_to_ref_type rt)
  | Some ([[{ it = Keyword "REF.EQ"; _ }]], []) -> RefEq
  | Some ([[{ it = Keyword "REF.I31"; _ }]], []) -> RefI31
  | Some (([{ it = Keyword "I31.GET"; _ }] :: _), [sx]) -> I31Get (sl_to_sx sx)
  | Some (([{ it = Keyword "STRUCT.NEW"; _ }] :: _), [idx; initop]) -> StructNew (sl_to_idx idx, sl_to_initop initop)
  | Some (([{ it = Keyword "STRUCT.GET"; _ }] :: _), [idx1; idx2; sx_opt]) -> StructGet (sl_to_idx idx1, sl_to_nat32 idx2, sl_to_opt sl_to_sx sx_opt)
  | Some (([{ it = Keyword "STRUCT.SET"; _ }] :: _), [idx1; idx2]) -> StructSet (sl_to_idx idx1, sl_to_nat32 idx2)
  | Some (([{ it = Keyword "ARRAY.NEW"; _ }] :: _), [idx; initop]) -> ArrayNew (sl_to_idx idx, sl_to_initop initop)
  | Some (([{ it = Keyword "ARRAY.NEW_FIXED"; _ }] :: _), [idx; n]) -> ArrayNewFixed (sl_to_idx idx, sl_to_nat32 n)
  | Some (([{ it = Keyword "ARRAY.NEW_ELEM"; _ }] :: _), [idx1; idx2]) -> ArrayNewElem (sl_to_idx idx1, sl_to_idx idx2)
  | Some (([{ it = Keyword "ARRAY.NEW_DATA"; _ }] :: _), [idx1; idx2]) -> ArrayNewData (sl_to_idx idx1, sl_to_idx idx2)
  | Some (([{ it = Keyword "ARRAY.GET"; _ }] :: _), [idx; sx_opt]) -> ArrayGet (sl_to_idx idx, sl_to_opt sl_to_sx sx_opt)
  | Some (([{ it = Keyword "ARRAY.SET"; _ }] :: _), [idx]) -> ArraySet (sl_to_idx idx)
  | Some ([[{ it = Keyword "ARRAY.LEN"; _ }]], []) -> ArrayLen
  | Some (([{ it = Keyword "ARRAY.COPY"; _ }] :: _), [idx1; idx2]) -> ArrayCopy (sl_to_idx idx1, sl_to_idx idx2)
  | Some (([{ it = Keyword "ARRAY.FILL"; _ }] :: _), [idx]) -> ArrayFill (sl_to_idx idx)
  | Some (([{ it = Keyword "ARRAY.INIT_DATA"; _ }] :: _), [idx1; idx2]) -> ArrayInitData (sl_to_idx idx1, sl_to_idx idx2)
  | Some (([{ it = Keyword "ARRAY.INIT_ELEM"; _ }] :: _), [idx1; idx2]) -> ArrayInitElem (sl_to_idx idx1, sl_to_idx idx2)
  | Some (([{ it = Keyword "EXTERN.CONVERT"; _ }] :: _), [op]) -> ExternConvert (sl_to_externop op)
  | Some (([{ it = Keyword "CONST"; _ }] :: _), [num]) -> Const (sl_to_phrase sl_to_num num)
  | Some (([{ it = Keyword "TEST"; _ }] :: _), [op]) -> Test (sl_to_testop op)
  | Some (([{ it = Keyword "COMPARE"; _ }] :: _), [op]) -> Compare (sl_to_relop op)
  | Some (([{ it = Keyword "UNARY"; _ }] :: _), [op]) -> Unary (sl_to_unop op)
  | Some (([{ it = Keyword "BINOP"; _ }] :: _), [op]) -> Binary (sl_to_binop op)
  | Some (([{ it = Keyword "CONVERT"; _ }] :: _), [op]) -> Convert (sl_to_cvtop op)
  | Some (([{ it = Keyword "VEC.CONST"; _ }] :: _), [vec]) -> VecConst (sl_to_phrase sl_to_vec vec)
  | Some (([{ it = Keyword "VEC.TEST"; _ }] :: _), [op]) -> VecTest (sl_to_vtestop op)
  | Some (([{ it = Keyword "VEC.UNARY"; _ }] :: _), [op]) -> VecUnary (sl_to_vunop op)
  | Some (([{ it = Keyword "VEC.BINARY"; _ }] :: _), [op]) -> VecBinary (sl_to_vbinop op)
  | Some (([{ it = Keyword "VEC.COMPARE"; _ }] :: _), [op]) -> VecCompare (sl_to_vrelop op)
  | Some (([{ it = Keyword "VEC.TERNARY"; _ }] :: _), [op]) -> VecTernary (sl_to_vternop op)
  | Some (([{ it = Keyword "VEC.CONVERT"; _ }] :: _), [op]) -> VecConvert (sl_to_vcvtop op)
  | Some (([{ it = Keyword "VEC.SHIFT"; _ }] :: _), [op]) -> VecShift (sl_to_vshiftop op)
  | Some (([{ it = Keyword "VEC.BITMASK"; _ }] :: _), [op]) -> VecBitmask (sl_to_vbitmaskop op)
  | Some (([{ it = Keyword "VEC.TESTBITS"; _ }] :: _), [op]) -> VecTestBits (sl_to_vvtestop op)
  | Some (([{ it = Keyword "VEC.UNARYBITS"; _ }] :: _), [op]) -> VecUnaryBits (sl_to_vvunop op)
  | Some (([{ it = Keyword "VEC.BINARYBITS"; _ }] :: _), [op]) -> VecBinaryBits (sl_to_vvbinop op)
  | Some (([{ it = Keyword "VEC.TERNARYBITS"; _ }] :: _), [op]) -> VecTernaryBits (sl_to_vvternop op)
  | Some (([{ it = Keyword "VEC.SPLAT"; _ }] :: _), [op]) -> VecSplat (sl_to_vsplatop op)
  | Some (([{ it = Keyword "VEC.EXTRACT"; _ }] :: _), [op]) -> VecExtract (sl_to_vextractop op)
  | Some (([{ it = Keyword "VEC.REPLACE"; _ }] :: _), [op]) -> VecReplace (sl_to_vreplaceop op)
  | _ -> failwith "Unsupported instr in sl_to_instr"

and sl_to_instr (value: Value.t) : Ast.instr = sl_to_phrase sl_to_instr' value

and sl_to_const (value: Value.t) : Ast.const =
  Wasm_interpreter.Source.((sl_to_list sl_to_instr value) @@ no_region)

and sl_to_global_type (value: Value.t) : Types.globaltype =
  match sl_case value with
  | Some (([{ it = Keyword "GlobalT"; _ }] :: _), [mut; vt]) ->
    GlobalT (sl_to_mut mut, sl_to_val_type vt)
  | _ -> failwith "Expected globaltype"

and sl_to_tag_type (value: Value.t) : Types.tagtype =
  match sl_case value with
  | Some (([{ it = Keyword "TagT"; _ }] :: _), [tu]) -> TagT (sl_to_typeuse tu)
  | _ -> failwith "Expected tagtype"

and sl_to_name (value: Value.t) : Ast.name = Unwrap.unwrap_text_v value |> Wasm_interpreter.Utf8.decode

and sl_to_addr_type (value: Value.t) : Types.addrtype =
  match sl_case value with
  | Some ([[{ it = Keyword "I32AT"; _ }]], []) -> I32AT
  | Some ([[{ it = Keyword "I64AT"; _ }]], []) -> I64AT
  | _ -> failwith "Expected addrtype"

and sl_to_limits (value: Value.t) : Types.limits =
  match value.it with
  | StructV valuefields ->
    let _atoms, values = List.split valuefields in
    (match values with
    | [min; max] -> { min = sl_to_u64 min; max = sl_to_opt sl_to_u64 max }
    | _ -> failwith "Expect 2 limits fields")
  | _ -> failwith "Expected limits"

and sl_to_table_type (value: Value.t) : Types.tabletype =
  match sl_case value with
  | Some (([{ it = Keyword "TableT"; _ }] :: _), [at; limits; rt]) -> TableT (sl_to_addr_type at, sl_to_limits limits, sl_to_ref_type rt)
  | _ -> failwith "Expected tabletype"

and sl_to_memory_type (value: Value.t) : Types.memorytype =
  match sl_case value with
  | Some (([{ it = Keyword "MemoryT"; _ }] :: _), [at; limits]) -> MemoryT (sl_to_addr_type at, sl_to_limits limits)
  | _ -> failwith "Expected memtype"

and sl_to_extern_type (value: Value.t) : Types.externtype =
  match sl_case value with
  | Some (([{ it = Keyword "ExtTagT"; _ }] :: _), [tt]) -> ExternTagT (sl_to_tag_type tt)
  | Some (([{ it = Keyword "ExtGlobalT"; _ }] :: _), [gt]) -> ExternGlobalT (sl_to_global_type gt)
  | Some (([{ it = Keyword "ExtMemoryT"; _ }] :: _), [mt]) -> ExternMemoryT (sl_to_memory_type mt)
  | Some (([{ it = Keyword "ExtTableT"; _ }] :: _), [tt]) -> ExternTableT (sl_to_table_type tt)
  | Some (([{ it = Keyword "ExtFunct"; _ }] :: _), [tu]) -> ExternFuncT (sl_to_typeuse tu)
  | _ -> failwith "Expected externtype"

and sl_to_tag' (value: Value.t) : Ast.tag' =
  match sl_case value with
  | Some (([{ it = Keyword "Tag"; _ }] :: _), [tt]) -> Tag (sl_to_tag_type tt)
  | _ -> failwith "Expected tag"

and sl_to_tag (value: Value.t) : Ast.tag = sl_to_phrase sl_to_tag' value

and sl_to_global' (value: Value.t) : Ast.global' =
  match sl_case value with
  | Some (([{ it = Keyword "Global"; _ }] :: _), [gt; const]) -> Global (sl_to_global_type gt, sl_to_const const)
  | _ -> failwith "Expected global"

and sl_to_global (value: Value.t) : Ast.global = sl_to_phrase sl_to_global' value

and sl_to_memory' (value: Value.t) : Ast.memory' =
  match sl_case value with
  | Some (([{ it = Keyword "Memory"; _ }] :: _), [mt]) -> Memory (sl_to_memory_type mt)
  | _ -> failwith "Expected memory"

and sl_to_memory (value: Value.t) : Ast.memory = sl_to_phrase sl_to_memory' value

and sl_to_table' (value: Value.t) : Ast.table' =
  match sl_case value with
  | Some (([{ it = Keyword "Table"; _ }] :: _), [tt; const]) -> Table (sl_to_table_type tt, sl_to_const const)
  | _ -> failwith "Expected table"

and sl_to_table (value: Value.t) : Ast.table = sl_to_phrase sl_to_table' value

and sl_to_local' (value: Value.t) : Ast.local' =
  match sl_case value with
  | Some (([{ it = Keyword "Local"; _ }] :: _), [vt]) -> Local (sl_to_val_type vt)
  | _ -> failwith "Expected local"

and sl_to_local (value: Value.t) : Ast.local = sl_to_phrase sl_to_local' value

and sl_to_func' (value: Value.t) : Ast.func' =
  match sl_case value with
  | Some (([{ it = Keyword "Func"; _ }] :: _), [idx; locals; body]) -> Func (sl_to_idx idx, sl_to_list sl_to_local locals, sl_to_list sl_to_instr body)
  | _ -> failwith "Expected func"

and sl_to_func (value: Value.t) : Ast.func = sl_to_phrase sl_to_func' value

and sl_to_segment_mode' (value: Value.t) : Ast.segmentmode' =
  match sl_case value with
  | Some ([[{ it = Keyword "Passive"; _ }]], []) -> Passive
  | Some (([{ it = Keyword "Active"; _ }] :: _), [idx; const]) -> Active (sl_to_idx idx, sl_to_const const)
  | Some ([[{ it = Keyword "Declarative"; _ }]], []) -> Declarative
  | _ -> failwith "Expected segmentmode"

and sl_to_segment_mode (value: Value.t) : Ast.segmentmode = sl_to_phrase sl_to_segment_mode' value

and sl_to_data' (value: Value.t) : Ast.data' =
  match sl_case value with
  | Some (([{ it = Keyword "Data"; _ }] :: _), [bytes; mode]) -> Data (Unwrap.unwrap_text_v bytes, sl_to_segment_mode mode)
  | _ -> failwith "Expected data"

and sl_to_data (value: Value.t) : Ast.data = sl_to_phrase sl_to_data' value

and sl_to_elem' (value: Value.t) : Ast.elem' =
  match sl_case value with
  | Some (([{ it = Keyword "Elem"; _ }] :: _), [rt; consts; mode]) -> Elem (sl_to_ref_type rt, sl_to_list sl_to_const consts, sl_to_segment_mode mode)
  | _ -> failwith "Expected elem"

and sl_to_elem (value: Value.t) : Ast.elem = sl_to_phrase sl_to_elem' value

and sl_to_start' (value: Value.t) : Ast.start' =
  match sl_case value with
  | Some (([{ it = Keyword "Start"; _ }] :: _), [idx]) -> Start (sl_to_idx idx)
  | _ -> failwith "Expected start"

and sl_to_start (value: Value.t) : Ast.start = sl_to_phrase sl_to_start' value

and sl_to_externidx' (value: Value.t) : Ast.externidx' =
  match sl_case value with
  | Some (([{ it = Keyword "TagX"; _ }] :: _), [idx]) -> TagX (sl_to_idx idx)
  | Some (([{ it = Keyword "GlobalX"; _ }] :: _), [idx]) -> GlobalX (sl_to_idx idx)
  | Some (([{ it = Keyword "MemoryX"; _ }] :: _), [idx]) -> MemoryX (sl_to_idx idx)
  | Some (([{ it = Keyword "TableX"; _ }] :: _), [idx]) -> TableX (sl_to_idx idx)
  | Some (([{ it = Keyword "FuncX"; _ }] :: _), [idx]) -> FuncX (sl_to_idx idx)
  | _ -> failwith "Expected externidx"

and sl_to_externidx (value: Value.t) : Ast.externidx = sl_to_phrase sl_to_externidx' value

and sl_to_export' (value: Value.t) : Ast.export' =
  match sl_case value with
  | Some (([{ it = Keyword "Export"; _ }] :: _), [name; xx]) -> Export (sl_to_name name, sl_to_externidx xx)
  | _ -> failwith "Expected export"

and sl_to_export (value: Value.t) : Ast.export = sl_to_phrase sl_to_export' value

and sl_to_import' (value: Value.t) : Ast.import' =
  match sl_case value with
  | Some (([{ it = Keyword "Import"; _ }] :: _), [module_name; item_name; xt]) -> Import (sl_to_name module_name, sl_to_name item_name, sl_to_extern_type xt)
  | _ -> failwith "Expected import"

and sl_to_import (value: Value.t) : Ast.import = sl_to_phrase sl_to_import' value

and sl_to_type (value : Value.t) : Ast.type_ = sl_to_phrase sl_to_rec_type value

let sl_to_module' (value: Value.t) : Ast.module_' =
  match (value.note.typ, value.it) with
  | VarT ({ it = "module"; _ }, _), StructV valuefields ->
    let _atoms, values = List.split valuefields in
    (match values with
    | [
     types;
     tags;
     globals;
     memories;
     tables;
     funcs;
     datas;
     elems;
     start;
     imports;
     exports;
    ] ->
      {
        types = sl_to_list sl_to_type types;
        tags = sl_to_list sl_to_tag tags;
        globals = sl_to_list sl_to_global globals;
        memories = sl_to_list sl_to_memory memories;
        tables = sl_to_list sl_to_table tables;
        funcs = sl_to_list sl_to_func funcs;
        datas = sl_to_list sl_to_data datas;
        elems = sl_to_list sl_to_elem elems;
        start = sl_to_opt sl_to_start start;
        imports = sl_to_list sl_to_import imports;
        exports = sl_to_list sl_to_export exports;
      }
    | _ -> failwith "Expect 11 module fields")
  | _ -> failwith "Expect module with StructV, but different value is given."

let sl_to_module (value : Value.t) : Ast.module_ = sl_to_phrase sl_to_module' value
