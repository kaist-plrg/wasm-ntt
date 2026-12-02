(module (table (export "table64-10-inf") i64 10 funcref))

(register "test-table64-10-inf")

(module (import "test-table64-10-inf" "table64-10-inf" (table $tab64 i64 10 funcref)))

(module (table $tab64 (import "test-table64-10-inf" "table64-10-inf") i64 10 funcref))

(module (import "test-table64-10-inf" "table64-10-inf" (table i64 10 funcref)))

(module (import "test-table64-10-inf" "table64-10-inf" (table i64 10 funcref)))

(module (import "test-table64-10-inf" "table64-10-inf" (table i64 10 funcref)))

(module (import "test-table64-10-inf" "table64-10-inf" (table i64 5 funcref)))

(module (import "test-table64-10-inf" "table64-10-inf" (table i64 0 funcref)))
