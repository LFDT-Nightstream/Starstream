struct Inner { value: i64 }
enum Choice { Item(Inner) }

fn choose(input: Result<bool, Choice>) -> i64 {
    let Result::Err(choice) = input else { return 0; };
    let Choice::Item(Inner { value }) = choice;
    value
}
