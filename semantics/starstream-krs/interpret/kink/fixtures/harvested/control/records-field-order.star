import { blockHeight, currentSlot } from starstream:std/cardano;

struct Context {
    height: i64,
    slot: i64,
}

script fn make_context() {
    let value = Context {
        slot: runtime currentSlot(),
        height: runtime blockHeight(),
    };
}
