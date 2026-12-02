(assert_invalid
  (module (func (result i32) (global.get 0)))
  "unknown global"
)
