(module
  (table i64 1 funcref)
  (func (export "grow") (param i64) (result i64)
    (table.grow (ref.null func) (local.get 0))
  )
  (func (export "size") (result i64) (table.size))
)
