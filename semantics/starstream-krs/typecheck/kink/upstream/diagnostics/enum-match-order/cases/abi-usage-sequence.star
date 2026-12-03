abi Probe {
    fn foo();
}

enum Color {
    Red,
    Green,
}

fn test(c: Color, x: Utxo) {
    if x is Probe {
        x.foo();
        match c {
            Color::Red => {
                x.foo();
            },
        }
    }
}
