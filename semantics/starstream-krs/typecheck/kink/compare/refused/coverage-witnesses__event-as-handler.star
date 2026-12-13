abi Observer2_Box {
    event Read2_Value();
}

script fn run() {
    try {} with Read2_Value() {}
}
