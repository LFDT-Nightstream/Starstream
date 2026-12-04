contract;

import { choose, later } from "./helper.star";

script fn run() -> i64 {
    choose(true);
    later()
}
