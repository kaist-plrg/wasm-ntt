(assert_invalid (module (func (result i32) (i32.ctz (i64.const 0)))) "type mismatch")
