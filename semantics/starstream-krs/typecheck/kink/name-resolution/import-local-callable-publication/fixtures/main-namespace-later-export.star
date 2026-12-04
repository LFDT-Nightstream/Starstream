contract;

import Middle from "./middle.star";

script fn run() -> i64 { Middle::later(7); missing() }
