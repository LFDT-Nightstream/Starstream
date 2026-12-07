contract;

token Nft {
    storage {
        let mut collection: u64;
        let mut id: u16;
    }

    mint fn create(pub collection_: u64, pub id_: u16) {
        runtime assert_coordination_script_is_from_this_contract();

        collection = collection_;
        id = id_;
    }

    impl Token {
        fn attach(to: Utxo) { }
        fn detach(source: Utxo) { }
    }
}

// coroutine_id is an instance of Collection
utxo Collection {
    storage {
        let mut total: u16;
        let mut count: u16;
    }

    main fn create(pub total_: u16) {
        total = total_;

        yield();
    }

    pub fn mint_nft() -> Nft {
        if (count >= total) {
            error;
        }

        count = count + 1;
        // TODO: get self's coroutine ID from runtime instead of 0.
        // maybe `coroutine_id()` with a builtin CoroutineId type?
        Nft::create(0, count)
    }

    pub fn garbage_collect() {
        // Allow this Utxo to die if its final NFT has been minted.
        // Separate because methods which `resume;` currently must return unit.
        if (count >= total) {
            resume;
        }
    }
}

script fn initialize(total: u16) -> Collection {
    Collection::create(total)
}

// TODO: `destination: Attach<Nft>` interface type to express only those Utxos
// which are known not to outright forbid the `Nft` token.
script fn mint(destination: Utxo, collection: Collection, amount: u16) {
    let mut start = 0;

    while (start < amount) {
        collection.mint_nft().attach(destination);

        start = start + 1;
    }

    collection.garbage_collect();
}
