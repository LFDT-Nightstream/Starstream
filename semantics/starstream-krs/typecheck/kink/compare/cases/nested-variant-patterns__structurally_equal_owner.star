enum Inner { Alpha(i64), Beta, Gamma }
enum Outer { Wrap(Inner), Other }
enum Different { Alpha(i64), Beta, Gamma }
fn test(value: Outer) -> i64 {
    match value {
        Outer::Wrap(Different::Alpha(n)) => { n },
        _ => { 0 },
    }
}
