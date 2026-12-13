import cardano from starstream:std/cardano;

fn f() -> i64 {
    runtime cardano::blockHeight()
}
