(assert_invalid
  (module
    (type $parent1 (sub (struct)))
    (type $parent2 (sub (struct)))
    (type $child (sub $parent1 $parent2 (struct))))
  "multiple supertypes"
)
