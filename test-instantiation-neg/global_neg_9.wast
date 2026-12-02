(assert_invalid
  (module (global i32 (f32.const 0)))
  "type mismatch"
)
