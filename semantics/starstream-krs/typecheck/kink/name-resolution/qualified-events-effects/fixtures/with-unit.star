contract;
import definitions from "./defs.star";

script fn run() {
    try {
        let _ = raise definitions::Ask();
    } with definitions::Color::Red() {
        7
    }
}
