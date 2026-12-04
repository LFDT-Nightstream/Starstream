import { PublicKey as MatrixFlags } from starstream:std/ledger;

struct Inner { value: i64 }

struct Holder {
    flags: MatrixFlags,
    inner: Inner,
}

fn partition_fixed(input: Holder) -> i64 {
    match input {
        Holder { flags: (true, _), inner: Inner { value: _ } } => { 1 },
        Holder { flags: (false, _), inner: Inner { value: _ } } => { 2 },
    }
}

fn wildcard_fixed(input: Holder) -> i64 {
    match input {
        Holder { flags: _, inner: Inner { value: _ } } => { 3 },
    }
}
