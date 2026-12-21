contract;

import { new_vault, raise_hook } from "./other.star";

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

utxo Safe {
    main fn new() {
        yield(Guarded);
    }

    impl Guarded {
        fn guarded() {
            runtime assert_coordination_script_is_from_this_contract();
        }
    }
}

test "A handler may call private methods of its own contract" {
    try {
        raise_hook();
    } with Hook() {
        Safe::new().guarded();
    }
}

test "A handler may not call private methods of the raising contract" {
    try {
        raise_hook();
    } with Hook() {
        let vault = new_vault();
        if vault is Guarded {
            vault.guarded();
        }
    }
}

test "A handler in a method may not call private methods for an outside script" {
    let vault = new_vault();
    if vault is Relay {
        vault.guarded_from_handler();
    }
}

test "A method of another contract may not call private methods for this script" {
    let vault = new_vault();
    if vault is Relay {
        try {
            vault.guard_target();
        } with Target() {
            let safe: Utxo = Safe::new();
            safe
        }
    }
}
