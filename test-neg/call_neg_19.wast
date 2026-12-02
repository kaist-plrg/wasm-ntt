(assert_invalid
  (module (func $max-func (call 4294967295)))
  "unknown function"
)
