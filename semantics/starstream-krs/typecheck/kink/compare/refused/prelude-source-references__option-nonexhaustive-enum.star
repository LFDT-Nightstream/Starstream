struct Inner { value: i64 }
enum Choice { Item(Inner), Empty }

fn choose(input: Option<Choice>) -> i64 {
    let Option::Some(choice) = input else { return 0; };
    let Choice::Item(Inner { value }) = choice;
    value
}
