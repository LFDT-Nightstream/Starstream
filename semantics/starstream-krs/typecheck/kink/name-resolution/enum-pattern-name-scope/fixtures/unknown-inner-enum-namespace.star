import Provider from "./provider.star";
fn choose(state: Provider::State) -> i64 {
    match state { Provider::Missing::Present => { 1 }, _ => { 0 } }
}
