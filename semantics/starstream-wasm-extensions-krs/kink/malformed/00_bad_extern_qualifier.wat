;; Unknown extern-name qualifier must be rejected by the parser.
(component
  (type $f (func))
  (import "a" (bogus-qual "x") (func (type $f)))
)
