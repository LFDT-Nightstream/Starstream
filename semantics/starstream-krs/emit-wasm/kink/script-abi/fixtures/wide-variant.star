contract;

import { one } from "./one.star";

struct Block {
    first: (i64, i64, i64, i64, i64, i64, i64, i64),
    second: (i64, i64, i64, i64, i64, i64, i64, i64),
}

enum Input {
    Empty,
    Full(Block),
}

script fn wide(value: Input) -> i64 {
    one()
}
