struct Key {
    number: i64,
}

struct Envelope {
    key: Key,
}

script fn read(envelope: Envelope) -> i64 {
    envelope.key.number
}
