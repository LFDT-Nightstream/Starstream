;; Invoking a non-existent Core Wasm export (`invoke-core-export-missing`).

(module
  (func (export "ok") (result i32) (i32.const 1))
)

(invoke "missing_export")
