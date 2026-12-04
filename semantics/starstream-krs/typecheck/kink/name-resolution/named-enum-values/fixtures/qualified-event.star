contract;
import defs from "./defs.star";

script fn run() {
    let _ = defs::Shape::Plain;
    emit defs::Shape();
}
