contract;

import { Shade as Kept, later } from "./shade.star";

script fn run(value: Kept) -> i64 { later(); missing() }
