abi Probe {
    fn foo();
}

enum Color {
    Red,
    Green,
}

fn test(c: Color, x: Utxo) {
    if x is Probe {
        match c {
            Color::Red => {
                x.foo();
                x.foo();
            },
        }
    }
}
