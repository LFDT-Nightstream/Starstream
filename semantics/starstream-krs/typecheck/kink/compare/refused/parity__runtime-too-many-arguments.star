import { blockHeight as height } from starstream:std/cardano;

script fn run() -> i64 {
    runtime height(true)
}
