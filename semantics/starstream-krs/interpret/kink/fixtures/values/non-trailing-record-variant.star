enum Choice {
    Neither,
    Pay(i64)
}

struct Order {
    price: i64,
    paid: bool
}

script fn quote(order: Order) -> i64 {
    let choice = if (order.paid) {
        Choice::Pay(order.price)
    } else {
        Choice::Neither
    };
    match choice {
        Choice::Pay(amount) => { amount },
        Choice::Neither => { 0 }
    }
}
