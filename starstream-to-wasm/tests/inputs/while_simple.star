script fn main() {
    let mut foo = 0;
    while (foo < 10) {
        foo = foo + 1;
    }
}

abi Loops {
    event Count(pub n: i64);
}

fn and_after_if(b: bool) -> i64 {
    let mut n = 0;
    if (b) {
        n = 1;
    }
    while (n < 3 && b) {
        n = n + 1;
    }
    n
}

fn or_after_let(a: bool, b: bool) -> i64 {
    let c = a && b;
    let mut n = 0;
    while (n < 3 || c && n < 5) {
        n = n + 1;
    }
    n
}

fn if_condition_after_if(b: bool) -> i64 {
    let mut n = 0;
    if (b) {
        n = 1;
    } else {
        n = 2;
    }
    while (if (b) {
        n < 3
    } else {
        n < 5
    }) {
        n = n + 1;
    }
    n
}

fn if_body_after_while(b: bool) -> i64 {
    let mut n = 0;
    while (n < 3) {
        if (b) {
            n = n + 1;
        } else {
            n = n + 2;
        }
    }
    let mut m = 0;
    while (m < 3) {
        if (m == 1) {
            n = n + 10;
        } else {
            n = n + 100;
        }
        m = m + 1;
    }
    n
}

test "Loops after other branches" {
    emit Count(and_after_if(true));
    emit Count(and_after_if(false));
    emit Count(or_after_let(true, true));
    emit Count(or_after_let(true, false));
    emit Count(if_condition_after_if(true));
    emit Count(if_condition_after_if(false));
    emit Count(if_body_after_while(true));
    emit Count(if_body_after_while(false));
}
