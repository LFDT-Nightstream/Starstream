token Coin {
    mint fn new() {
        let _tmp = disclose(1);
    }

    impl Token {
        fn attach(u: Utxo) {
            let _tmp = disclose(2);
            missing;
        }

        fn detach(u: Utxo) {
            let _tmp = disclose(3);
        }
    }

    burn fn skipped() {
        let _tmp = disclose(4);
    }
}
