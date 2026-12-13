import { TokenReleased } from starstream:effects/std;

script fn run() {
    try {} with TokenReleased(token) {}
}
