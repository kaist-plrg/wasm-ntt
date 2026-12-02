(assert_invalid
  (module (global i32 (global.get 0)))
  "unknown global"
)
