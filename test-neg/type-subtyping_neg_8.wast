(assert_invalid
  (module (func (param (ref null none)) (result (ref null noextern)) (local.get 0)))
  "type mismatch"
)
