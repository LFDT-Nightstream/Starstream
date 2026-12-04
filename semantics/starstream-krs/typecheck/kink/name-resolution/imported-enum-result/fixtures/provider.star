struct Point { value: i64, flag: bool }
struct Other { value: i64, flag: bool }
enum Positional { Item(Point) }
enum AlternatePositional { Item(Other) }
enum Named { Item { item: Point } }
enum AlternateNamed { Item { item: Other } }

fn positional() -> Positional {
    AlternatePositional::Item(Other { value: 41, flag: true })
}

fn named() -> Named {
    AlternateNamed::Item { item: Other { value: 43, flag: true } }
}
