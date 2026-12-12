import { blockHeight } from starstream:std/cardano;

fn f() -> i64 {
    runtime blockHeight()
}
