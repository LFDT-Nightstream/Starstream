abi Effects {
    effect Hello();
    effect Handoff(trigger: Utxo);
    effect HandoffMaybe(maybe: Option<Utxo>);
    event Log(pub point: u32);
}

abi Trigger {
    fn trigger();
}

abi HandOff {
    fn hand_off();
}

utxo HandOffUtxo {
    main fn new() {
        yield(HandOff);
    }

    impl HandOff {
        fn hand_off() {
            let trigger: Utxo = TriggerUtxo::new();
            raise Handoff(trigger);
        }
    }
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
    let trigger: Utxo = TriggerUtxo::new();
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

test "Handler takes the UTXO handle moved into an effect" {
    main()
}

script fn use_after_raise() {
    let trigger: Utxo = TriggerUtxo::new();
    try {
        raise Handoff(trigger);
    } with Handoff(moved) {
        emit Log(2);
    }
    if trigger is Trigger {
        emit Log(3);
    }
}

test "Using a UTXO handle after raising it traps" {
    use_after_raise()
}

script fn handoff_nested() {
    let trigger: Utxo = TriggerUtxo::new();
    try {
        raise HandoffMaybe(Option::Some(trigger));
    } with HandoffMaybe(maybe) {
        match maybe {
            Option::Some(trigger) => {
                if trigger is Trigger {
                    try {
                        trigger.trigger();
                    } with Hello() {
                        emit Log(2);
                    }
                }
            },
            Option::None => { },
        }
    }
}

test "Handler takes a UTXO handle nested in an effect parameter" {
    handoff_nested()
}

script fn handoff_from_utxo() {
    let source: Utxo = HandOffUtxo::new();
    if source is HandOff {
        try {
            source.hand_off();
        } with Handoff(trigger) {
            if trigger is Trigger {
                try {
                    trigger.trigger();
                } with Hello() {
                    emit Log(3);
                }
            }
        }
    }
}

test "Handler takes a UTXO handle that another instance moved into an effect" {
    handoff_from_utxo()
}
