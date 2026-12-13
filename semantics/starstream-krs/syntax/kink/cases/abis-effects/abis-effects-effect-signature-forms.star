
abi Effects {
    effect Nothing();
    effect Notice(point: i64);
    effect Flag() -> bool;
    effect Replace(previous: i64, pub changed: bool, units: u64) -> (i64, bool);
}
