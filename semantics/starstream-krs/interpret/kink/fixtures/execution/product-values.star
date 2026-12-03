script fn update_tuple(seed: u8) -> u8 {
    let mut product = ((3, true), 4);
    product = ((seed, false), 4);
    let mut ((left, _), right) = product;
    left = left + 1;
    left + right
}

script fn ignore_trapping_member(seed: u8) -> u8 {
    let (_, kept) = (seed + 1, 10);
    kept
}

script fn tuple_contains_unit() -> i64 {
    let ((), (left, right)) = ((), (20, 22));
    left + right
}

script fn unit_result(explicit: bool) {
    if (explicit) {
        return;
    } else {
        ()
    }
}
