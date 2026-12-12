
token Ticket {
    mint fn issue(pub seed: u64, payload: (Option<u64>, bool),) {
        let original = payload;
    }
    storage {}
    burn fn redeem(pub ready: bool, payload: Result<u64, bool>,) -> (Result<u64, bool>, bool) {
        (payload, ready)
    }
}
