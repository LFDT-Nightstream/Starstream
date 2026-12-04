contract;

import Sources from "./resource.star";

script fn run() -> i64 { Sources::Counter::open(); 7 }
