struct Inner { flag: bool, value: i64 }
struct Other { flag: bool, value: i64 }
enum Actual { Item(Inner) }
enum Ascribed { Item(Other) }

fn f(input: Actual) -> i64 {
    let copy: Ascribed = input;
    let Actual::Item(Inner { flag, value }) = copy;
    value
}
