struct Inner { value: i64 }
enum Choice { Item(Inner) }

fn choose(input: Option<Option<Choice>>) -> i64 {
    let Option::Some(inner) = input else { return 0; };
    let Option::Some(choice) = inner else { return 0; };
    let Choice::Item(Inner { value }) = choice;
    value
}
