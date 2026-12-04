contract;

import Middle from "./shade.star";

script fn run(value: Middle::Shade) -> i64 { Middle::later(); missing() }
