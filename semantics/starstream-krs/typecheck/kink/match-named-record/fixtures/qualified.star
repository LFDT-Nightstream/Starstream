import Types from "./point.star";
fn choose(choice: Types::Point) -> i64 {
    match choice {
        Types::Point { value, flag: true } => { value },
        Types::Point { flag: false, value } => { value + 1 },
    }
}
