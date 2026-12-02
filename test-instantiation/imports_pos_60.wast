(module (memory (export "memory-2-4") 2 4))

(register "test-memory-2-4")

(module (import "test-memory-2-4" "memory-2-4" (memory 2)))

(module (import "test-memory-2-4" "memory-2-4" (memory 1)))

(module (import "test-memory-2-4" "memory-2-4" (memory 0)))

(module (import "test-memory-2-4" "memory-2-4" (memory 2 4)))

(module (import "test-memory-2-4" "memory-2-4" (memory 1 4)))

(module (import "test-memory-2-4" "memory-2-4" (memory 0 4)))

(module (import "test-memory-2-4" "memory-2-4" (memory 2 5)))

(module (import "test-memory-2-4" "memory-2-4" (memory 2 6)))
