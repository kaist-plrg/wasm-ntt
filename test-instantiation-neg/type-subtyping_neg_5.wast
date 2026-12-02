(assert_invalid
  (module (func (param (ref null nofunc)) (result (ref null any)) (local.get 0)))
  "type mismatch"
)
