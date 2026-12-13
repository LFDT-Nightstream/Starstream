struct Local { value: i64, flag: bool }
struct Other { value: i64, flag: bool }

fn choose(choice: bool) -> i64 {
    let input = if (choice) { Local { value: 1, flag: true } } else { return 7; };
    input.value
}
