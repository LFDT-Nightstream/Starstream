contract;

import { Counter as Kept, later } from "./resource.star";

script fn run(value: Kept) -> i64 { later(); missing() }
