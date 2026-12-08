contract;
import { Coin as Currency, Counter } from "./defs.star";

script fn run() {
    let coin: Currency = Currency::create();
    let holder: Utxo = Counter::new();
    coin.attach(holder);
}
