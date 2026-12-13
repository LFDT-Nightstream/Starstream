;; `(implements "...")` on a function import must be refused (only instances allowed).
(component
  (component $c
    (import "f" (implements "a:b/c") (func (result u32)))
  )
  (instance (instantiate $c))
)
