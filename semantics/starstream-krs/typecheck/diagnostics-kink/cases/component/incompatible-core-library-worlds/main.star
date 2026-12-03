import A from "./a.wasm";
import B from "./b.wasm";

script fn run() -> i64 {
    A::ping() + B::ping()
}
