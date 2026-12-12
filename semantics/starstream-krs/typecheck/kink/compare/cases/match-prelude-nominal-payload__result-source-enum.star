struct Inner { value: i64 }
enum Choice { Item(Inner) }

fn choose(input: Result<Choice, i64>) -> i64 {
    let Result::Ok(choice) = input else { return 0; };
    let Choice::Item(Inner { value }) = choice;
    value
}
