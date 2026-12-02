(module (table (export "table64-10-20") i64 10 20 funcref))

(register "test-table64-10-20")

(module (import "test-table64-10-20" "table64-10-20" (table i64 10 funcref)))

(module (import "test-table64-10-20" "table64-10-20" (table i64 5 funcref)))

(module (import "test-table64-10-20" "table64-10-20" (table i64 0 funcref)))

(module (import "test-table64-10-20" "table64-10-20" (table i64 10 20 funcref)))

(module (import "test-table64-10-20" "table64-10-20" (table i64 5 20 funcref)))

(module (import "test-table64-10-20" "table64-10-20" (table i64 0 20 funcref)))

(module (import "test-table64-10-20" "table64-10-20" (table i64 10 25 funcref)))

(module (import "test-table64-10-20" "table64-10-20" (table i64 5 25 funcref)))

(module (import "test-table64-10-20" "table64-10-20" (table i64 0 25 funcref)))
