import { blockHeight as height, currentSlot } from starstream:std/cardano;

script fn height_value() -> i64 {
    runtime height()
}

script fn context() -> i64 {
    runtime height();
    runtime currentSlot()
}
