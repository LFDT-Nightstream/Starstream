import {
    currentSlot as slot,
    blockHeight,
} from starstream:std/cardano;

script fn context() -> i64 {
    runtime slot() + runtime blockHeight()
}
