import Provider from "./provider.star";
fn choose(state: Provider::State) -> i64 {
    match state { Missing::State::Present => { 1 }, _ => { 0 } }
}
