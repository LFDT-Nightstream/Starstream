import Helpers from "./helper.star";
fn f(choice: Helpers::Choice) -> i64 {
    let Helpers::Choice::Missing = choice else { return 0; };
    1
}
