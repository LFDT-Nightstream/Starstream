contract;

token Nft {
    storage {
        let mut id: u16;
    }

    mint fn create(pub identifier: u16) {
        assert_coordination_script_is_from_this_contract();

        id = identifier;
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

    main fn create(pub t: u16) {
        total = t;

        yield();
    }

    pub fn mint_nft() -> Nft {
        if (count >= total) {
            error;
        }

        count = count + 1;

        Nft::create(count)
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

    // TODO: add collection types
    while (start < amount) {
        collection.mint_nft().attach(destination);

        start = start + 1;
    }

    collection.garbage_collect();
}

test {
    initialize(10);
}
