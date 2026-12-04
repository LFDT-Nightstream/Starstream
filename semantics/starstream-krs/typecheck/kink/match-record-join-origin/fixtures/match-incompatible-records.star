struct Local { value: i64, flag: bool }
struct Other { flag: bool, value: i64 }

fn choose(choice: bool) -> i64 {
    let input = match (choice) {
        true => { Local { value: 1, flag: true } },
        false => { Other { value: 2, flag: false } },
    };
    input.value
}
