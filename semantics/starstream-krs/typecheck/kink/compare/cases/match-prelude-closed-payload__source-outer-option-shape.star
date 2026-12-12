struct Inner { value: i64 }
enum MatrixFlag { None, Some(Inner) }

fn partition(input: MatrixFlag) -> i64 {
    match input {
        Option::Some(Inner { value }) => { value },
        Option::None => { 0 },
    }
}
