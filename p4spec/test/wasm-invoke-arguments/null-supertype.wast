(module (func (export "f") (param eqref)))
(assert_return (invoke "f" (ref.null any)))
