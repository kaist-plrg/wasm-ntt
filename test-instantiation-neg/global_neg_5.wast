(assert_invalid
  (module (global f32 (f32.neg (f32.const 1))))
  "constant expression required"
)
