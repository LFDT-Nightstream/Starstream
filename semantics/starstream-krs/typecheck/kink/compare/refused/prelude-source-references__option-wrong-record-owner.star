struct Inner { value: i64 }
struct Foreign { value: i64 }
enum Choice { Item(Inner) }

fn choose(input: Option<Choice>) -> i64 {
    let Option::Some(choice) = input else { return 0; };
    let Choice::Item(Foreign { value }) = choice;
    value
}
