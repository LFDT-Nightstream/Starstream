contract;

abi Hooks {
    effect Hook();
    effect Target() -> Utxo;
}

abi Guarded {
    fn guarded();
}

abi Relay {
    fn guarded_from_handler();
    fn guard_target();
}

utxo Vault {
    main fn new() {
        yield(Guarded, Relay);
    }

    impl Guarded {
        fn guarded() {
            runtime assert_coordination_script_is_from_this_contract();
        }
    }

    impl Relay {
        fn guarded_from_handler() {
            try {
                raise Hook();
            } with Hook() {
                call_guarded();
            }
        }
        fn guard_target() {
            let target = raise Target();
            if target is Guarded {
                target.guarded();
            }
        }
    }
}

fn call_guarded() {
    Vault::new().guarded();
}

script fn new_vault() -> Utxo {
    Vault::new()
}

script fn raise_hook() {
    raise Hook();
}
