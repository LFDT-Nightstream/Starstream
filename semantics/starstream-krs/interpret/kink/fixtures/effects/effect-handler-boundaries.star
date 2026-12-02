abi Effects {
    effect Silence();
    effect Ignore();
    effect Calculate(value: u32) -> u32;
    event Log(value: u32);
}

fn main() {
    raise Silence();
    return;
    emit Log(99);
}

test "Empty handler and routine return" {
    try {
        main();
        emit Log(2);
    } with Silence() { }
}

test "Handler search and value argument" {
    try {
        try {
            emit Log(raise Calculate(2 + 3));
        } with Ignore() { }
    } with Calculate(value) {
        value * 2
    } with Ignore() { }
}

test "Return from unit handler" {
    try {
        raise Silence();
        emit Log(3);
    } with Silence() {
        return;
        emit Log(99);
    }
}

test "Unsigned handler result overflows" {
    try {
        emit Log(raise Calculate(4294967295));
    } with Calculate(value) {
        value + 1
    }
}
