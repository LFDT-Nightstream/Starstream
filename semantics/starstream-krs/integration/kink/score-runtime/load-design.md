# Direct host calls for score loading

The original `load` test constructs `ScoreProgress::new` from Wasmtime and holds the returned resource in one store. Before each direct method call it reads the storage record. It runs that same method in a second, freshly instantiated store using the pre-call record, then compares the typed result and post-call storage. The test calls both getters after `finish`. The original fixture defines only the `example` coordinator, so an added coordinator that wraps these calls would change the entry boundary. [Pinned fixture](../../../../../examples/score.star) · [Native load and replay helper](../../../../../starstream-runtime/tests/score.rs)

## Interpreter boundary

Add two typed guest entry requests for the embedding: construct a resource by checked constructor declaration and call a method by checked declaration on a handle in the current guest session. Each accepts an ordered argument list and returns the typed result and the resulting resource view. The constructor returns a handle. The embedding owns the session and can run another request against it, or stage a sequence and observe each completion. A direct call should have a host completion marker rather than manufacturing a coordinator and its call trace.

Resolve requests against the selected contract's host member view. Include its constructors, public methods, and methods from checked ABI implementations. Require the target's declaration kind and owner to match the request and receiver. Private lexical methods stay in their current index. Constructor parameters and method parameters and results already exist in the checked vocabulary. Preserve them in linked member metadata so the embedding can reuse guest argument validation. Supplied arguments need arity and type checks, including resource arguments, before the member body runs. [Checked UTXO terms](../../../typed-ast/src/utxo.rs) · [Guest linking](../../../interpret/src/link.rs) · [Argument checks](../../../interpret/src/runtime/invocation.rs)

Reuse the existing instance allocation, `FreshResource`, activation, `Step::Execute`, suspension, resume, and storage operations. The current constructor and method execution paths already use these operations. Host requests need their own entry and completion rules. That keeps the existing source call path and source-call trace intact. [Guest configuration](../../../interpret/src/configuration.rs) · [Resource execution](../../../interpret/src/runtime/utxo.rs)

For an active resource, retain the existing `Live` checkpoint as the portable guest observation. The host creates an independent guest session from the same checked artifact and supplies the saved declaration, suspension point, storage, arguments, and locals as `HYDRATED`. The guest restores the continuation and its capabilities from the checked code and installs it under a session-local handle. Do not treat the numeric handle or a host-side record layout as portable. The checkpoint is tied to its originating checked image. No ledger input reference or transaction lineage belongs in these requests. [Existing restoration](../../../interpret/src/runtime/snapshot.rs) · [Separate ledger boundary](../handoffs/README.md)

## Host reachability and retirement

The native direct call uses an exported method on the resource handle. The fresh loader creates an empty host UTXO context and sets storage before that call. Its registration list remains empty in the replay. The source-language dispatch instead requires a live suspension and an advertised method. Retain that check for guest calls. Distinguish the host's direct ability to invoke an exported member, the guest's current suspension capabilities, and the registrations emitted in that session.

The guest's `Retired` view reports the resource identity. A direct host session that retains the handle can read a separate terminal checkpoint containing the checked resource declaration and typed storage. `RestoreTerminalResource` validates the declaration, storage layout, and handle before creating a retired instance. Active `HYDRATED` inputs carry resumable suspensions. The original native context becomes dropped when `finish` runs. Replaying either final getter in a fresh context leaves that context's dropped flag unset. Both models preserve terminal storage, and source calls still enforce resource liveness. [Terminal comparison](load-terminal/README.md)

## First exact lock

Use the unchanged fixture and the original first prefix `new()`, then `get_chips()`. Compare the constructor's zero storage, live suspension point, ordered registrations, and zero events. Save that actual checkpoint. Call `get_chips()` on the uninterrupted handle and on a second store restored from the checkpoint. Require the typed `U64(0)` result, unchanged storage and suspension point, and no application events in both. The replay's handle is scoped to the second store. Extend this with the original `get_mult()` and `plus_chips(1)` to exercise a changed checkpoint, keeping both preceding getters in order.

The full original loop repeats all thirteen calls and checks output events, including `score/finish(24)`, stable getter results after finish, native context flags and resource cleanup. The raw ordered native component storage fields, including `yield1` and `yield1-v1`, are storage ABI observations. Compare those within the native fixture until an explicit component-storage representation exists on the KRS side. Native Wasmtime table and stack assertions similarly stay with the host adapter unless a matching observable is supplied.

## Scratch rehydration witness

Adding these temporary coordinators to the fixture exercised the current endpoints without changing the checker or interpreter.

```star
script fn score_setup() { let prog = ScoreProgress::new(); }
script fn score_get(prog: ScoreProgress) -> u64 { prog.get_chips() }
script fn score_add_one(prog: ScoreProgress) { prog.plus_chips(1); }
script fn score_finish_then_get(prog: ScoreProgress) -> u64 {
    prog.finish();
    prog.get_chips()
}
```

`score_setup` returned a live checkpoint at point 1 with zeroed storage and all six methods. Passing that checkpoint as `HYDRATED` and its handle as an argument gave `U64(0)` through `score_get`. Two independent invocations of `score_add_one` from that same checkpoint each returned unit with `chips = 1`, `mult = 0`, and point 1. `score_finish_then_get` trapped with `unavailable-resource-method`, as expected for the source-call boundary. These probes establish active hydration and dispatch on a derived program. The [first getter comparison](load-prefix/README.md) uses direct host requests on the original source.
