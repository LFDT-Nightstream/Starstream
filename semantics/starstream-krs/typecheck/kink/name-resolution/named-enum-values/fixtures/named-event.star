contract;
import { Shape as Alias } from "./defs.star";

script fn run() {
    let _ = Alias::Plain;
    emit Alias();
}
