(assert_invalid
  (module
    (type $type-result-i64-vs-i32 (func (result i64)))
    (import "env" "table" (table $table 0 funcref))
    (func $type-result-i64-vs-i32 (param i32) (result i32)
      local.get 0
      return_call_indirect $table (type $type-result-i64-vs-i32)
    )
  )
  "type mismatch"
)
