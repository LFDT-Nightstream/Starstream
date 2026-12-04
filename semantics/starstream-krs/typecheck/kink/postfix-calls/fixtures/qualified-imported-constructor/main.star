contract;
import library from "./library.star";
script fn run() { let picked = (library::Choice::Picked)(2); let empty = (library::Choice::Empty)(); }
