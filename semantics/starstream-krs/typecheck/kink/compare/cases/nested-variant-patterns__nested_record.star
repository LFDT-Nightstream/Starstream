enum Inner { Header { field: i64, flagged: bool }, Rest }
enum Envelope { Variant { inner: Inner }, Empty }

fn read(value: Envelope) -> i64 {
    match value {
        Envelope::Variant { inner: Inner::Header { field, flagged } } => { field },
        Envelope::Variant { inner: Inner::Rest } => { 2 },
        Envelope::Empty => { 0 },
    }
}
