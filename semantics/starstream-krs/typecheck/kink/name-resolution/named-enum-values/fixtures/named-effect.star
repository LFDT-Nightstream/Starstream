contract;
import { Signal as Alias } from "./defs.star";

script fn run() {
    let choice = Alias::Stop;
    let _ = raise Alias();
}
