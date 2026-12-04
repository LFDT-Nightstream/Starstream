import { State as Renamed } from "./provider.star";
fn choose(state: Renamed) -> i64 {
    match state { Renamed::Present => { 1 }, Renamed::Missing => { 0 } }
}

fn keep(state: Renamed) -> Renamed {
    match state { Present => { Present } }
}
