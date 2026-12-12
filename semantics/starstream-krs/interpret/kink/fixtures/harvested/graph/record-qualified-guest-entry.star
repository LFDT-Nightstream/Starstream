contract;
import { Point as Position } from "./provider.star";
import Definitions from "./provider.star";

struct Local { value: i64, flag: bool }

fn local_value(input: Local) -> i64 {
    input.value
}

fn alias_value(input: Position) -> i64 {
    input.value
}

fn qualified_value(input: Definitions::Point) -> i64 {
    input.value
}

script fn run() -> i64 {
    let local: Local = Local { flag: false, value: 3 };
    let alias: Position = Position { flag: true, value: 7 };
    let qualified: Definitions::Point = Definitions::Point { flag: false, value: 11 };
    local_value(qualified) + alias_value(alias) + qualified_value(local)
}

test "Qualified Record Run" {
    let value: Definitions::Point = Definitions::Point { flag: false, value: 11 };
    let converted: Position = Position { flag: true, value: 7 };
    let local: Local = Local { flag: false, value: 3 };
    let sum = local_value(value) + alias_value(converted) + qualified_value(local);
    if (sum != 21) { error; }
}
