struct Local { value: i64, flag: bool }
struct Other { value: i64, flag: bool }

fn choose(choice: bool) -> i64 {
    let input = match (choice) {
        true => { Local { value: 1, flag: true } },
        false => { return 7; },
    };
    input.value
}
