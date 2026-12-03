utxo Inspect {
    storage { let mut allowed: bool; }
    main fn make(pub gate: bool, pub disabled: bool) {
        allowed = gate && !disabled;
        yield();
    }
    pub fn update(pub gate: bool, pub active: bool) {
        allowed = disclose((gate || !active) != false);
    }
}
