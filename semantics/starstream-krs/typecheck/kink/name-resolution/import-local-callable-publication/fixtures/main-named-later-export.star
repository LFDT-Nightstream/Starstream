contract;

import { later } from "./middle.star";

script fn run() -> i64 { later(7); missing() }
