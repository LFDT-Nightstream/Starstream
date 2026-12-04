abi Effects {
    effect Hello();
    effect Handoff(trigger: Utxo);
    event Log(point: u32);
}

abi Trigger {
    fn trigger();
}

utxo TriggerUtxo {
    main fn new() {
        yield(Trigger);
    }

    impl Trigger {
        fn trigger() {
            raise Hello();
        }
    }
}

script fn main() {
    let trigger = TriggerUtxo::new();
    try {
        raise Handoff(trigger);
    } with Handoff(trigger) {
        if trigger is Trigger {
            try {
                trigger.trigger();
            } with Hello() {
                emit Log(1);
            }
        }
    }
}

test "Handler uses a borrowed UTXO handle carried by an effect" {
    main()
}
