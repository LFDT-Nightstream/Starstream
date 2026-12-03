contract;

import { work } from "../fixtures/callee.star";

script fn run() -> i64 {
    work(true)
}
