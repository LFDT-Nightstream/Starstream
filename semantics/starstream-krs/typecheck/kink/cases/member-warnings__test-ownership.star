fn unrelated() {}

test "repeated" {
    let _tmp = disclose(1);
}

test {
    let _tmp = disclose(2);
}

test "repeated" {
    let _tmp = disclose(3);
}

test {
    let _tmp = disclose(4);
}
