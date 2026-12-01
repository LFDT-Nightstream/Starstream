struct LineItem {
    unit_price: i64,
    count: i64,
    taxable: bool,
}

script fn measure(item: LineItem) -> i64 {
    if (!item.taxable) {
        0
    } else {
        item.unit_price * (item.count + 1)
    }
}
