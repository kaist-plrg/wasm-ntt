(assert_invalid
  (module
    (type $type-result-fewer (func (result i32)))
    (func $type-result-fewer (param (ref $type-result-fewer)) (result i32 i32)
      local.get 0
      return_call_ref $type-result-fewer
    )
  )
  "type mismatch"
)
