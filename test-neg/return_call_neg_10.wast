(assert_invalid
  (module
    (func $type-result-more (result i32 i32) unreachable)
    (func (result i32)
      return_call $type-result-more
    )
  )
  "type mismatch"
)
