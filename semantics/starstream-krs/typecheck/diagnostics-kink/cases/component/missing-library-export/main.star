import { ping } from "./library.wasm";

script fn run() -> i64 {
    ping()
}
