(module
  (type $av (array (mut v128)))

  (data $d "\00\01\02\03\04\05\06\07\08\09\0a\0b\0c\0d\0e\0f")

  (func (export "new") (result i32)
    (i32x4.extract_lane 3
      (array.get $av
        (array.new_data $av $d (i32.const 0) (i32.const 1))
        (i32.const 0)
      )
    )
  )
)
