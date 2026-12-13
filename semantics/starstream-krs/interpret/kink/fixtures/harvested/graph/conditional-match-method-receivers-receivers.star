abi Observations {
    event Value(value: i64);
}

utxo Counter {
    main fn open() {
        yield();
    }

    pub fn value(argument: i64) -> i64 {
        emit Value(40);
        argument
    }
}

fn argument() -> i64 {
    emit Value(30);
    3
}

fn select_conditional(flag: bool) -> i64 {
    (if (flag) {
        emit Value(10);
        Counter::open()
    } else {
        emit Value(20);
        Counter::open()
    }).value(argument())
}

fn select_match(flag: bool) -> i64 {
    (match flag {
        true => {
            emit Value(50);
            Counter::open()
        },
        false => {
            emit Value(60);
            Counter::open()
        },
    }).value(argument())
}

test "Conditional method receiver order" {
    emit Value(select_conditional(true));
    emit Value(select_conditional(false));
}

test "Match method receiver order" {
    emit Value(select_match(true));
    emit Value(select_match(false));
}
