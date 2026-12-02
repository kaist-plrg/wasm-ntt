(module (memory (export "memory64-2-inf") i64 2))

(register "test-memory64-2-inf")

(module (import "test-memory64-2-inf" "memory64-2-inf" (memory i64 2)))

(module (memory (import "test-memory64-2-inf" "memory64-2-inf") i64 2))

(module (import "test-memory64-2-inf" "memory64-2-inf" (memory i64 2)))

(module (import "test-memory64-2-inf" "memory64-2-inf" (memory i64 1)))

(module (import "test-memory64-2-inf" "memory64-2-inf" (memory i64 0)))
