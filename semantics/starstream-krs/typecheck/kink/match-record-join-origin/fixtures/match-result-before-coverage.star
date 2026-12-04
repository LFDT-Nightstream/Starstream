struct Local { value: i64, flag: bool }

fn choose(choice: (bool, bool)) -> i64 {
    let input = match (choice) {
        (true, _) => { Local { value: 1, flag: true } },
        (_, true) => { true },
    };
    input.value
}
