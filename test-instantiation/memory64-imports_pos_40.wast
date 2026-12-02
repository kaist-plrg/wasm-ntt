(module (memory (export "memory64-2-4") i64 2 4))

(register "test-memory64-2-4")

(module (import "test-memory64-2-4" "memory64-2-4" (memory i64 2)))

(module (import "test-memory64-2-4" "memory64-2-4" (memory i64 1)))

(module (import "test-memory64-2-4" "memory64-2-4" (memory i64 0)))

(module (import "test-memory64-2-4" "memory64-2-4" (memory i64 2 4)))

(module (import "test-memory64-2-4" "memory64-2-4" (memory i64 1 4)))

(module (import "test-memory64-2-4" "memory64-2-4" (memory i64 0 4)))

(module (import "test-memory64-2-4" "memory64-2-4" (memory i64 2 5)))

(module (import "test-memory64-2-4" "memory64-2-4" (memory i64 1 5)))

(module (import "test-memory64-2-4" "memory64-2-4" (memory i64 0 5)))
