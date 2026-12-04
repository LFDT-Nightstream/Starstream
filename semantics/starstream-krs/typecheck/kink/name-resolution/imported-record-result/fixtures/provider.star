struct Point { value: i64, flag: bool }
struct Other { value: i64, flag: bool }

fn produce() -> Point {
    Other { flag: true, value: 17 }
}
