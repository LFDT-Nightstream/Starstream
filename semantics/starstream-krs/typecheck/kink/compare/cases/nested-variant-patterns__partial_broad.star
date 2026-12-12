enum Inner { Alpha(i64), Beta, Gamma }
enum Outer { Wrap(Inner), Other }
fn test(value: Outer) -> i64 {
    match value {
        Outer::Wrap(Inner::Alpha(n)) => { n },
        Outer::Wrap(_) => { 4 },
        Outer::Other => { 0 },
    }
}
