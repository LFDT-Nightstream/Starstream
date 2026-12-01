(component $comp_res_canon
  (type $r0 (resource (rep i32)))
  (type $r1 (resource (rep i32) (dtor 0)))
  (type $own_r0 (own $r0))
  (type $bor_r1 (borrow $r1))
  (type $ft (func (param "self" $bor_r1) (result $own_r0)))

  (core func (canon resource.new $r0))
  (core func $rnew (canon resource.new $r0))
  (core func (canon resource.drop $r0))
  (core func $rdrop (canon resource.drop $r0))
  (core func (canon resource.rep $r0))
  (core func $rrep (canon resource.rep $r0))

  (func (type $ft) (canon lift (core func 0) string-encoding=utf8 (memory 0) (realloc 1) (post-return 2)))
  (func $lf1 (type $ft) (canon lift (core func $rnew) string-encoding=utf16))
  (func (param "a" string) (result u32) (canon lift (core func 0) string-encoding=latin1+utf16))
  (func $lf2 (param "a" string) (result u32) (canon lift (core func 0)))

  (core func (canon lower (func $lf1) string-encoding=utf8 (memory 0) (realloc 1)))
  (core func $lw1 (canon lower (func $lf2) string-encoding=latin1+utf16 (post-return 2)))
)
