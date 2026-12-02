(module
  (table 1 funcref)
  (func (export "grow") (param i32) (result i32)
    (table.grow (ref.null func) (local.get 0))
  )
  (func (export "size") (result i32) (table.size))
)
