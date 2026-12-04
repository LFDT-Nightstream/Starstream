enum Inner { Value(bool), Empty }
enum Other { Value(bool), Empty }
enum Left { Item(Inner), Named { item: Inner }, Empty }
enum Right { Item(Other), Named { item: Other }, Empty }

fn read_left(input: Left) -> i64 {
    0
}

fn read_right(input: Right) -> i64 {
    0
}
