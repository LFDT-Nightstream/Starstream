abi Trace {
    event Mark(value: i64);
}

utxo Meter {
    storage {
        let mut value: i64;
    }

    main fn new() {
        value = 10;
        yield();
    }

    pub fn get() -> i64 {
        value
    }

    pub fn increment(amount: i64) -> i64 {
        value = value + disclose(amount);
        value
    }

    pub fn finish() {
        resume;
    }
}

fn leaf(view: Meter, amount: i64) -> i64 {
    view.increment(amount)
}

fn choose(view: Meter, left: bool) -> i64 {
    if (left) {
        leaf(view, 3)
    } else {
        leaf(view, 5)
    }
}

fn finish_leaf(view: Meter) {
    view.finish();
}

fn finish_if(view: Meter, should_finish: bool) {
    if (should_finish) {
        finish_leaf(view);
    }
}

test "Owner reads after left borrow" {
    let meter = Meter::new();
    emit Mark(choose(meter, true));
    emit Mark(meter.get());
}

test "Owner reads after right borrow" {
    let meter = Meter::new();
    emit Mark(choose(meter, false));
    emit Mark(meter.get());
}

test "Untaken nested retirement" {
    let meter = Meter::new();
    finish_if(meter, false);
    emit Mark(meter.get());
}

test "Owner reads after nested retirement" {
    let meter = Meter::new();
    finish_if(meter, true);
    emit Mark(81);
    emit Mark(meter.get());
}
