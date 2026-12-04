contract;

import helpers from "./helper.star";

script fn run() -> i64 {
    helpers::choose(11);
    helpers::later()
}
