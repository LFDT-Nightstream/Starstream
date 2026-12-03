enum RecreatedOption {
    None,
    Some(i32),
}

enum RecreatedResult {
    Ok(i64),
    Err(bool),
}

struct PreludeEnvelope {
    contents: (Option<i64>, Result<i64, bool>),
}

struct RecreatedEnvelope {
    contents: (RecreatedOption, RecreatedResult),
}

script fn convert(input: PreludeEnvelope) -> RecreatedEnvelope {
    input
}
