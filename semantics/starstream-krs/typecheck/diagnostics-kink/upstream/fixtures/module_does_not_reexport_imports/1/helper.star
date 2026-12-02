import { blockHeight } from starstream:std/cardano;
fn current() -> i64 { runtime blockHeight() }
