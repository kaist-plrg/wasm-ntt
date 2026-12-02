(assert_invalid
  (module (func (param (ref null noextern)) (result (ref null any)) (local.get 0)))
  "type mismatch"
)
