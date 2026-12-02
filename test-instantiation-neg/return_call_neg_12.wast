(assert_invalid
  (module
    (func $type-result-i64-vs-i32 (result i64) unreachable)
    (func (result i32)
      return_call $type-result-i64-vs-i32
    )
  )
  "type mismatch"
)
