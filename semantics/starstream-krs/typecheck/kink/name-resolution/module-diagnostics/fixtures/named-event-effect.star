contract;
import { Ping as Signal, Ask as Query } from "./defs.star";

script fn run() -> i64 {
    emit Signal(disclose(1));
    raise Query()
}
