enum Inner { A, B }
enum Outer { Both(Inner, Inner), Other }

fn test(value: Outer) -> i64 {
    match value {
        Outer::Both(Inner::A, _) => { 1 },
        Outer::Both(Inner::B, Inner::A) => { 2 },
        Outer::Both(Inner::B, Inner::B) => { 3 },
        Outer::Other => { 0 },
    }
}
