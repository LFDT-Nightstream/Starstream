;; Active data segment out of bounds during module instantiation (`finish-data-active-oob`).

(module
  (memory 1)
  (data (i32.const 65536) "x")
)
