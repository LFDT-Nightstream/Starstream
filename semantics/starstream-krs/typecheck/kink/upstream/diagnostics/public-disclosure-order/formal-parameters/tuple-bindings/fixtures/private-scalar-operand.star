utxo Inspect {
    storage { let mut allowed: bool; }
    main fn make(pub gate: bool, active: bool) {
        allowed = gate && active;
    }
}
