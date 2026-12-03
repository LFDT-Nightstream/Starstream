# Implementation plan

- See [Starstream language specification](docs/language-spec.md) for details on the language currently implemented.
- See [Codebase structure](./README.md#codebase-structure) for details on the components in this repository.

## TODOs

Ledger/sandbox/CLI features:

- [ ] sandbox shows current "input" ledger state (starts empty)
- [ ] sandbox allows calling coordination scripts with arguments, can pass existing UTXOs as input (JS console?)
- [ ] sandbox shows "output" ledger state after running, with "save" button that copies it to the "input"
- [ ] split and recombine code/state for compression of Utxo storage
- [ ] deduplication
  - optimized storage for duplicated nested components
  - compiler keeps structure to make this possible
- [ ] ledger can run from a sqlite .db or similar, not just from memory
- [ ] (?) auto-load compiled contracts from `artifacts/` directory w/o explicit deploy

Language features:

- [ ] tokens
  - [x] encode whether fn is `burn` or `mint` for runtime
  - [ ] linearity enforcement in typechecker
  - [ ] allow calling detach by index
  - [ ] double-dispatch so both Utxo and Token must approve of attach/detaches
- [ ] check that variables across yield points are disclosed
- [ ] allow calling some code in "witness" / unproven mode
- [ ] ability to loop over outstanding UTXOs of a type (DEX support) (needs spec work?)
- [ ] standard library and prelude
  - [ ] `Address` type
  - [ ] `PublicKey` type
    - [x] definition
    - [ ] decide real bit count (`list<u8, 32>`? `u64; u64; u64; u64`?)
  - [ ] `TokenReleased` effect
    - [x] definition
    - [ ] runtime emits it on Utxo drop (req. effect handling)

Low priority / waiting:

- [ ] heap types
  - waiting on [lazy value lowering][383] and/or component GC support
  - [ ] `string` and string literals (WIT support)
  - [ ] builtin container `List<T>` (WIT support)
- standard library and prelude
  - [ ] builtin cryptographic functions (may require `list<u8>` / `list<u8, 32>` types)
    - [ ] sha256
    - [ ] poseidon2
- [ ] extra WIT functionality
  - [ ] owned and borrowed resource handles
  - [ ] flags types
  - [ ] declare intent to export a particular WIT world, compiler errors if it's not satisfied
- [ ] import externals from arbitrary `.wit` files
  - use case: embedding in a ledger/chain/etc. that isn't hardcoded in the compiler
  - [ ] by path
  - [ ] by WIT package expression, follows standard(?) search path
    - semi-standard `wit/` directory
    - is there a more formal standard for collecting the WIT universe from disk?
- [ ] typedefs
  - [ ] basic `type A = B;`
  - [ ] export `pub type A = B;` to WIT
- [ ] `char` type (is it u32 or `Field<21>`?)
- [ ] fields and foreign field arithmetic (important for interop)
  - maybe `Field<N>` or `Int<N>`, `UInt<N>`
  - how to implement?
- pattern matching miscellany
  - [ ] maybe allow exhaustive patterns as LHS of function parameters?
  - [ ] positional field access (`t.0`)
- [ ] error
  - [x] basic `error` expression that fails the transaction
  - [ ] allow declaring custom errors like `abi MyAbi { error FooErr(param: i32); }`
  - [ ] allow `error FooErr(17)` expressions

Research:

- try out [Verus](https://github.com/verus-lang/verus) as a way to verify the reference interpreter
- debugger

[383]: https://github.com/WebAssembly/component-model/issues/383
