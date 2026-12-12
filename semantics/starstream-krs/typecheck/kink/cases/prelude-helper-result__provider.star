struct Inner { value: i64 }

fn identity(input: Result<(Option<bool>, bool), Inner>) -> Result<(Option<bool>, bool), Inner> {
    input
}

fn plain(input: Inner) -> Inner {
    input
}
