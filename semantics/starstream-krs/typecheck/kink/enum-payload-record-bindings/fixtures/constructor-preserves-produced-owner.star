struct Inner { flag: bool, value: i64 }
struct Other { flag: bool, value: i64 }
enum Actual { Item(Inner) }
enum Ascribed { Item(Other) }

fn f(input: Actual) -> i64 {
    let Ascribed::Item(Inner { flag, value }) = Actual::Item(Inner { flag: true, value: 51 });
    value
}
