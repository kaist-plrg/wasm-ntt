(assert_invalid
  (module
    (type $type-result-more (func (result i32 i32)))
    (func $type-result-more (param (ref $type-result-more)) (result i32)
      local.get 0
      return_call_ref $type-result-more
    )
  )
  "type mismatch"
)
