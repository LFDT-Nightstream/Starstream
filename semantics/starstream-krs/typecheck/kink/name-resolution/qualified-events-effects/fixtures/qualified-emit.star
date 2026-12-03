contract;
import definitions from "./defs.star";

script fn run() {
    emit definitions::Ping(disclose(1));
}
