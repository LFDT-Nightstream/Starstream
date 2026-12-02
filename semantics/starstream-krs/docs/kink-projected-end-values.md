# Accept typed projected values in KINK end comparisons

An end view applies the same function to both the definition's and the implementation's raw cells.
KINK decodes the implementation's answer at the raw cell type before evaluating the view.
A named `observer` changes where that function runs.
Starstream's native runtime can report the lifecycle of a UTXO and its registered method identities, while the interpreter's `GuestOutcome` also contains storage and activation state.
To compare the lifecycle, the native adapter needs to supply the result of the view directly.

## Reproduction

Create a standalone crate with the following files.
Set the `k` dependency path to the `krs` facade in the same k-rust checkout as the executable.

`Cargo.toml`

```toml
[package]
name = "end-view-codomain-probe"
version = "0.1.0"
edition = "2024"

[dependencies]
k = { package = "krs", path = "/absolute/path/to/k-rust/krs/crates/krs" }

[package.metadata.krs]
k-namespace = "END-VIEW-CODOMAIN-PROBE"

[package.metadata.krs.definitions.main]

[workspace]
```

`src/lib.rs`

```rust
use k::Term;
use k::builtin::{Bool, Int, KSequence};

k::sorts! { Cmd: k::KItem; }

#[k::constructors(sort = Cmd, result = k::KResult)]
pub enum Input {
    #[k::syntax("finishProbe")]
    Finish(),
}

#[k::configuration]
pub struct Machine {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub n: Int,
}

impl Machine {
    #[k::init]
    pub fn init(#[k::config_var(name = "PGM", main)] pgm: Cmd, start: Int) -> Self {
        Self { k: k::k![pgm], n: start }
    }
}

k::rules! {
    for Machine;
    finish: { k: [Input::Finish()], n } => { k: [], n: n + 1 };
}

#[k::function(total, internal)]
pub fn IsPositive(n: Term<Int>) -> Term<Bool> {
    n > 0
}
```

`kink/FLOW.toml`

```toml
[spec]
krs = { package = "end-view-codomain-probe", definition = "main" }

[[program]]
id = "positive"
text = "finishProbe"
inputs = { start = 0 }

[[projection]]
name = "is-positive"
kind = "end"
compare = ["n"]
views = { n = "IsPositive" }

[[implementation]]
name = "native"
command = ["bun", "observe.ts"]
given = "inputs"
omits = ["k"]
views = [{ projection = "is-positive", required = true }]
```

`kink/observe.ts`

```typescript
const { inputs } = await Bun.stdin.json() as { inputs: { start: number } };
const n = inputs.start + 1;
const value = Bun.env.RAW_END_PROBE === "1" ? n : n > 0;
console.log(JSON.stringify({ end: "final", cells: { n: value }, readings: [] }));
```

Run the comparison in the crate directory.

```sh
krs kink compare --corpus kink --output json
RAW_END_PROBE=1 krs kink compare --corpus kink --output json
```

The first command exits 2 with a malformed answer because `cells.n` holds `true` at sort `Int`.
The second exits 0 with `equal` after applying `IsPositive` to raw `1` on both sides.

## Requested behavior

Let an implementation opt into supplying typed results for a named end view.
Describe the requested cells and the view's result types in the request.
Evaluate the view on the definition's side and decode the implementation's projected value at the corresponding result type.
Require a raw cell when a selected view compares that cell directly.
Keep existing raw answers and symmetric evaluation available.

For this fixture the projected Boolean `true` should compare `equal`, `false` should compare `different`, and a value of the wrong result type should be malformed.
The raw `1` answer should continue to compare `equal`.
If the view has no decided value on the definition's side, the comparison should remain inconclusive.
