struct Holder { empty: bool, value: i64 }

fn choose(input: Holder) -> i64 {
    let Holder { typo: _, empty: (), value } = input;
    value
}
