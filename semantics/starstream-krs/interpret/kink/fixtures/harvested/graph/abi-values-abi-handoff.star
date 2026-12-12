abi Reader {
    fn get() -> i64;
}

abi Events {
    event Read(value: i64);
}

utxo Box {
    main fn new() {
        yield(Reader);
    }

    impl Reader {
        fn get() -> i64 {
            return 43;
        }
    }
}

fn view(resource: Utxo) -> Reader {
    if resource is Reader {
        resource
    } else {
        error
    }
}

fn read(value: Reader) -> i64 {
    return value.get();
}

script fn run() {
    let resource = Box::new();
    let alias = view(resource);
    emit Read(read(alias));
}
