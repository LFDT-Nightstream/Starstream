struct BurnInfo {
    fee: u64,
    active: bool,
}

enum BurnKind {
    Empty,
    Pair(u64, bool),
    Detail { delta: u64 },
}

token Coin {
    storage {
        let mut total: u64;
    }

    mint fn new() {
        total = 10;
    }

    burn fn burn_values(pair: (u64, bool), info: BurnInfo, kind: BurnKind) -> u64 {
        let (base, flag) = pair;
        let extra = match kind {
            BurnKind::Empty => { 0 },
            BurnKind::Pair(n, _) => { n },
            BurnKind::Detail { delta } => { delta },
        };
        if (flag) {
            total - base - info.fee - extra
        } else {
            total
        }
    }

    impl Token {
        fn attach(to: Utxo) { }
        fn detach(source: Utxo) { }
    }
}

script fn burn_compound() -> u64 {
    let coin = Coin::new();
    coin.burn_values((2, true), BurnInfo { fee: 1, active: true }, BurnKind::Detail { delta: 4 })
}
