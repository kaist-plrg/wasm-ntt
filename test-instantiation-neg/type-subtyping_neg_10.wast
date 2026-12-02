(assert_invalid
  (module (func (param (ref null noextern)) (result (ref null none)) (local.get 0)))
  "type mismatch"
)
