(module
  (type $arrref (array (mut i31ref)))

  (global $g_src (ref $arrref)
    (array.new_fixed $arrref 3 (ref.i31 (i32.const 1)) (ref.i31 (i32.const 2)) (ref.i31 (i32.const 3))))
  (global $g_dst (ref $arrref)
    (array.new $arrref (ref.i31 (i32.const 0)) (i32.const 3)))

  (func (export "array_get_nth") (param $1 i32) (result i32)
    (i31.get_u (array.get $arrref (global.get $g_dst) (local.get $1)))
  )

  (func (export "array_copy") (param $1 i32) (param $2 i32) (param $3 i32)
    (array.copy $arrref $arrref (global.get $g_dst) (local.get $1) (global.get $g_src) (local.get $2) (local.get $3))
  )

  (func (export "array_copy_overlap")
    (array.copy $arrref $arrref (global.get $g_dst) (i32.const 1) (global.get $g_dst) (i32.const 0) (i32.const 2))
  )
)
