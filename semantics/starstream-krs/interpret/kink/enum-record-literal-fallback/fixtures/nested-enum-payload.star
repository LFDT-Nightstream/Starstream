enum Detail {
    Item { code: u8, value: i64 },
    Missing,
}

enum Entry {
    Item { detail: Detail, ready: bool },
    Missing,
}

fn choose(entry: Entry) -> i64 {
    let Entry::Item { detail: Detail::Item { code: 0b10, value }, ready: true } = entry else {
        return -31;
    };
    value
}

abi Observations { event Value(value: i64); }

test "Nested enum record payload and tag fallback" {
    emit Value(choose(Entry::Item { detail: Detail::Item { code: 2, value: 42 }, ready: true }));
    emit Value(choose(Entry::Item { detail: Detail::Item { code: 1, value: 42 }, ready: true }));
    emit Value(choose(Entry::Item { detail: Detail::Missing, ready: true }));
    emit Value(choose(Entry::Missing));
}
