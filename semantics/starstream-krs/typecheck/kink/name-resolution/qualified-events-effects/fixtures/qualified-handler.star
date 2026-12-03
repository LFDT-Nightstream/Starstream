contract;
import definitions from "./defs.star";
import { Ask } from "./defs.star";

script fn run() {
    try {
        let _ = raise Ask();
    } with definitions::Ask() {
        7
    }
}
