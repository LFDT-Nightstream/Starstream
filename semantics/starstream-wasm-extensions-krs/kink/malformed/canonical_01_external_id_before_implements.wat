;; Out-of-order qualifiers: `(external-id ...)` before `(implements ...)` is
;; rejected by the strict canonical WAT printer grammar `(implements)? (version-suffix)? (external-id)?`.
;; (Excluded from Wasmtime compare because `wast 263` accepts unordered qualifiers.)
(component
  (component $a)
  (instance $i (instantiate $a))
  (export "v" (external-id "id-1") (implements "a:b/c") (instance $i))
)
