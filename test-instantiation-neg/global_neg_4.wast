(assert_invalid
  (module (global f32 (local.get 0)))
  "constant expression required"
)
