token Coin {
    mint fn new() {
        let _tmp = disclose(1);
    }

    burn fn destroy() {
        let _tmp = disclose(2);
    }

    fn helper() {
        let _tmp = disclose(3);
    }

    impl Token {
        fn attach(u: Utxo) {
            let _tmp = disclose(4);
        }

        fn detach(u: Utxo) {
            let _tmp = disclose(5);
        }
    }
}
