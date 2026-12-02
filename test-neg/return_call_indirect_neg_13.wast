(assert_invalid
  (module
    (type $type-result-more (func (result i32 i32)))
    (import "env" "table" (table $table 0 funcref))
    (func $type-result-more (param i32) (result i32)
      local.get 0
      return_call_indirect $table (type $type-result-more)
    )
  )
  "type mismatch"
)
