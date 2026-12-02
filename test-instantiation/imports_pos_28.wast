(module (table (export "table-10-inf") 10 funcref))

(register "test-table-10-inf")

(module (import "test-table-10-inf" "table-10-inf" (table 10 funcref)))

(module (import "test-table-10-inf" "table-10-inf" (table 5 funcref)))

(module (import "test-table-10-inf" "table-10-inf" (table 0 funcref)))
