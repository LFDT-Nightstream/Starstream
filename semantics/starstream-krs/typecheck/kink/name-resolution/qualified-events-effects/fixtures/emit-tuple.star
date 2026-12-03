contract;
import definitions from "./defs.star";

script fn run() {
    emit definitions::Color::Rgb(disclose(3));
}
