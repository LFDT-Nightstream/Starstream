// Wrapper module exposing top-cell-arity `[[end]]` predicates for standalone
// `kink-flow` (`kink-flow check` / `kink-flow compare`), keeping `definition.k`
// untouched as emitted directly by `wasm-krs`.

requires "definition.k"

module WASM-KINK
  imports WASM

  syntax Bool ::= "wasmFinished" "("
      KCell "," ValstackCell "," LocalsCell "," CurmodCell "," FuncsCell ","
      TablesCell "," MemsCell "," GlobalsCell "," ElemsCell "," DatasCell ","
      ModsCell "," CompinstsCell "," CompfuncsCell "," CompresdtorsCell ","
      NamedinstsCell "," ActiveinstCell "," NextaddrCell "," ResultsCell "," StatusCell
    ")" [function, total, symbol(wasmFinished)]

  rule wasmFinished (
      _:KCell , _:ValstackCell , _:LocalsCell , _:CurmodCell , _:FuncsCell ,
      _:TablesCell , _:MemsCell , _:GlobalsCell , _:ElemsCell , _:DatasCell ,
      _:ModsCell , _:CompinstsCell , _:CompfuncsCell , _:CompresdtorsCell ,
      _:NamedinstsCell , _:ActiveinstCell , _:NextaddrCell , _:ResultsCell ,
      <status> # done </status>
    ) => true [label(wasm-kink-finished)]
  rule wasmFinished (
      _:KCell , _:ValstackCell , _:LocalsCell , _:CurmodCell , _:FuncsCell ,
      _:TablesCell , _:MemsCell , _:GlobalsCell , _:ElemsCell , _:DatasCell ,
      _:ModsCell , _:CompinstsCell , _:CompfuncsCell , _:CompresdtorsCell ,
      _:NamedinstsCell , _:ActiveinstCell , _:NextaddrCell , _:ResultsCell ,
      _:StatusCell
    ) => false [owise, label(wasm-kink-finished-owise)]

  syntax Bool ::= "wasmRefused" "("
      KCell "," ValstackCell "," LocalsCell "," CurmodCell "," FuncsCell ","
      TablesCell "," MemsCell "," GlobalsCell "," ElemsCell "," DatasCell ","
      ModsCell "," CompinstsCell "," CompfuncsCell "," CompresdtorsCell ","
      NamedinstsCell "," ActiveinstCell "," NextaddrCell "," ResultsCell "," StatusCell
    ")" [function, total, symbol(wasmRefused)]

  rule wasmRefused (
      _:KCell , _:ValstackCell , _:LocalsCell , _:CurmodCell , _:FuncsCell ,
      _:TablesCell , _:MemsCell , _:GlobalsCell , _:ElemsCell , _:DatasCell ,
      _:ModsCell , _:CompinstsCell , _:CompfuncsCell , _:CompresdtorsCell ,
      _:NamedinstsCell , _:ActiveinstCell , _:NextaddrCell , _:ResultsCell ,
      <status> # trapped ( _:String ) </status>
    ) => true [label(wasm-kink-refused)]
  rule wasmRefused (
      _:KCell , _:ValstackCell , _:LocalsCell , _:CurmodCell , _:FuncsCell ,
      _:TablesCell , _:MemsCell , _:GlobalsCell , _:ElemsCell , _:DatasCell ,
      _:ModsCell , _:CompinstsCell , _:CompfuncsCell , _:CompresdtorsCell ,
      _:NamedinstsCell , _:ActiveinstCell , _:NextaddrCell , _:ResultsCell ,
      _:StatusCell
    ) => false [owise, label(wasm-kink-refused-owise)]
endmodule
