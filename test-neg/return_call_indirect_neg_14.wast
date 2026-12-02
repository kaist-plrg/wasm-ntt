(assert_invalid
  (module
    (type $type-result-fewer (func (result i32)))
    (import "env" "table" (table $table 0 funcref))
    (func $type-result-fewer (param i32) (result i32 i32)
      local.get 0
      return_call_indirect $table (type $type-result-fewer)
    )
  )
  "type mismatch"
)
