(assert_invalid
  (module (global i32 (nop)))
  "constant expression required"
)
