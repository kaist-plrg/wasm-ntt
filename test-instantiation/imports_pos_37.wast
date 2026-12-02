(module (table (export "table-10-20") 10 20 funcref))

(register "test-table-10-20")

(module (import "test-table-10-20" "table-10-20" (table 10 funcref)))

(module (import "test-table-10-20" "table-10-20" (table 5 funcref)))

(module (import "test-table-10-20" "table-10-20" (table 0 funcref)))

(module (import "test-table-10-20" "table-10-20" (table 10 20 funcref)))

(module (import "test-table-10-20" "table-10-20" (table 5 20 funcref)))

(module (import "test-table-10-20" "table-10-20" (table 0 20 funcref)))

(module (import "test-table-10-20" "table-10-20" (table 10 25 funcref)))

(module (import "test-table-10-20" "table-10-20" (table 5 25 funcref)))

(module (import "test-table-10-20" "table-10-20" (table 0 25 funcref)))
