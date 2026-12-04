script fn example() -> bool {
    let signed_left: i64 = -1;
    let signed_right: i64 = -1;
    let unsigned_left: u64 = 9223372036854775808;
    let unsigned_right: u64 = 9223372036854775808;

    !(signed_left < signed_right)
        && !(signed_left > signed_right)
        && signed_left <= signed_right
        && signed_left >= signed_right
        && !(unsigned_left < unsigned_right)
        && !(unsigned_left > unsigned_right)
        && unsigned_left <= unsigned_right
        && unsigned_left >= unsigned_right
}
