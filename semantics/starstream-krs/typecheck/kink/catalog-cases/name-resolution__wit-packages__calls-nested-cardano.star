import context from starstream:std;
script fn height() -> i64 { runtime context::cardano::blockHeight() }
