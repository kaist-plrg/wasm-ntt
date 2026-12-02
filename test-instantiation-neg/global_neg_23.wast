(assert_invalid
  (module (func (i32.const 0) (global.set 0)))
  "unknown global"
)
