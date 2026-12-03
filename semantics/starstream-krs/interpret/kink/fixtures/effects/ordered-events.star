abi Public_Receipt {
    event ActivityXML_2Ready(payload: i64, confirmed: bool, code: u8);
}

script fn report() -> i64 {
    1
}

test "Record receipts" {
    emit ActivityXML_2Ready(report(), true, 0);
    emit ActivityXML_2Ready(7, false, 255);
}

test "Trap in event argument" {
    emit ActivityXML_2Ready(report(), true, 0);
    emit ActivityXML_2Ready(7, error, 255);
}
