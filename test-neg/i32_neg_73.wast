(assert_invalid (module (func (result i32) (i32.popcnt (i64.const 0)))) "type mismatch")
