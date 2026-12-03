utxo Inspect {
    storage { let mut allowed: bool; }
    main fn make(pub gate: bool, active: bool) {
        allowed = disclose(gate && disclose(active));
    }
}
