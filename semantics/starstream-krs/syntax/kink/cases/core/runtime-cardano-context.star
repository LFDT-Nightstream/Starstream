import { blockHeight as height, currentSlot } from starstream:std/cardano;

script fn context() -> i64 {
    runtime height();
    runtime currentSlot()
}
