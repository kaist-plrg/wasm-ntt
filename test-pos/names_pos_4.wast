(module
  ;; Test the escapes \r, \' and \u{...} with an underscore in names.
  (func (export "\r") (result i32) (i32.const 0))
  (func (export "\'") (result i32) (i32.const 1))
  (func (export "\u{1_F600}") (result i32) (i32.const 2))
)
