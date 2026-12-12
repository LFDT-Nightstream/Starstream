enum Inner {
    Full { value: i64 },
    Empty,
}

enum Outer {
    Full(Inner),
    Empty,
}

utxo Stored {
    storage {
        let mut state: Outer;
    }

    main fn new() {
        yield();
    }

    pub fn read_default() -> i64 {
        match state {
            Outer::Full(inner) => {
                match inner {
                    Inner::Full { value } => { value },
                    Inner::Empty => { 98 },
                }
            },
            Outer::Empty => { 99 },
        }
    }
}
