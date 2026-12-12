enum Inner { Alpha(i64), Beta, Gamma }
enum Outer { Wrap(Inner), Other }
fn test(value: Outer) -> i64 {
    match value {
        Outer::Wrap(Inner::Alpha(n)) => { n },
        Outer::Wrap(Inner::Alpha(n)) => { n },
        Outer::Other => { 0 },
        Outer::Wrap(Inner::Beta) => { 2 },
        Outer::Wrap(Inner::Gamma) => { 3 },
    }
}
