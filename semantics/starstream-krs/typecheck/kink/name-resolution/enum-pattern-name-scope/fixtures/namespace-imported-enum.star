import Provider from "./provider.star";
fn choose(state: Provider::State) -> i64 {
    match state { Provider::State::Present => { 1 }, Provider::State::Missing => { 0 } }
}
