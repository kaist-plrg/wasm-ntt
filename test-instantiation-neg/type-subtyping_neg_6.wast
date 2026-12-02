(assert_invalid
  (module (func (param (ref null none)) (result (ref null nofunc)) (local.get 0)))
  "type mismatch"
)
