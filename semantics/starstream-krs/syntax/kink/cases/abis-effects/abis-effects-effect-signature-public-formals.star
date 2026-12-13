
abi Effects {
    effect Leading(pub first: i64, last: bool,);
    effect Trailing(first: i64, pub last: pkg::Result<bool>,) -> ();
    effect All(pub first: bool, pub last: (u32, i64)) -> pkg::Value<u64>;
}
