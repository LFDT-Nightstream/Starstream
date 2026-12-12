script fn local_value() -> i64 {
    let mut outside: i64 = 2;
    let inner = {
        let hidden: i64 = 5;
        outside = outside + 3;
        hidden + outside
    };
    outside + inner
}

script fn branch_value(choose: bool) -> i64 {
    let value = if (choose) {
        let branch: i64 = 5;
        branch + 7
    } else {
        let branch: i64 = 2;
        branch + 7
    };
    value + 1
}

script fn statement_scope() -> i64 {
    let mut outside: i64 = 1;
    {
        let extra: i64 = 2;
        outside = outside + extra;
    }
    {}
    outside
}

script fn explicit_return() -> i64 {
    let unreachable = {
        return 31;
    };
    99
}
