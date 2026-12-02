enum First {
    Alpha,
}

enum Second {
    Beta,
}

fn test(value: First) {
    match value {
        Second::Beta => {
            ()
        },
    }
}
