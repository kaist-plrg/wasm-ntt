(module (memory (export "memory-2-inf") 2))

(register "test-memory-2-inf")

(module (import "test-memory-2-inf" "memory-2-inf" (memory 2)))

(module (memory (import "test-memory-2-inf" "memory-2-inf") 2))

(module (import "test-memory-2-inf" "memory-2-inf" (memory 2)))

(module (import "test-memory-2-inf" "memory-2-inf" (memory 1)))

(module (import "test-memory-2-inf" "memory-2-inf" (memory 0)))
