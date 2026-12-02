(assert_invalid
  (module
    (type $type-result-i64-vs-i32 (func (result i64)))
    (func $type-result-i64-vs-i32 (param (ref $type-result-i64-vs-i32)) (result i32)
      local.get 0
      return_call_ref $type-result-i64-vs-i32
    )
  )
  "type mismatch"
)
