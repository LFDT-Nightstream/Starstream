struct Inner { flag: bool, value: i64 }
struct Other { flag: bool, value: i64 }
enum Left { Item(Inner), Named { item: Inner }, Empty }
enum Right { Item(Other), Named { item: Other }, Empty }

fn read_left(input: Left) -> i64 {
    0
}

fn read_right(input: Right) -> i64 {
    0
}
