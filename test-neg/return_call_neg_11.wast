(assert_invalid
  (module
    (func $type-result-fewer (result i32) unreachable)
    (func (result i32 i32)
      return_call $type-result-fewer
    )
  )
  "type mismatch"
)
