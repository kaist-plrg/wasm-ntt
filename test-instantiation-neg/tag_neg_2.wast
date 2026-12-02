(assert_invalid
  (module (import "" "" (tag (result i32))))
  "non-empty tag result type"
)
