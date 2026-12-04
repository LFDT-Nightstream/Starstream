module LEXICAL-BOUNDARY
  syntax Pgm ::= "let" Ty "=" Atom [symbol(bind)]
               | "cmp" Atom ">=" Atom [symbol(compare)]
               | "method" "(" ")" [symbol(emptyFormals)]
  syntax Ty ::= "A" [symbol(simpleType)]
              | "G" "<" Ty ">" [symbol(generic)]
              | "(" ")" [symbol(unitType)]
  syntax Atom ::= "v" [symbol(variable)]
endmodule
