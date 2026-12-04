import Provider from "./provider.star";
fn choose(state: Provider::State) -> i64 {
    match state { Provider::State::Absent => { 1 }, _ => { 0 } }
}
