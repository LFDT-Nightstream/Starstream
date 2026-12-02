abi First {
    effect Pause();
}

abi Second {
    effect Continue();
}

script fn main() {
    try {
        raise Pause();
        raise Continue();
    } with Pause() { } with Continue() { }
}
