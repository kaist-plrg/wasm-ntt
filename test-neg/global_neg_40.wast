(assert_invalid
  (module
    (global $g funcref (ref.null func))
    (table $t 10 funcref (global.get $g))
  )
  "unknown global"
)
