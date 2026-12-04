struct Inner { flag: bool, value: i64 }
struct Other { flag: bool, value: i64 }
enum Actual { Named { item: Inner } }
enum Ascribed { Item(Other) }

fn f(input: Actual) -> i64 {
    let Actual::Named { item: Inner { flag, value } } = Actual::Named { item: Inner { flag: true, value: 53 } };
    value
}
