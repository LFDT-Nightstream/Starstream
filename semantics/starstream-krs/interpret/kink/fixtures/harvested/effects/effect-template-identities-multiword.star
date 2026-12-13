abi MyAbi {
    effect MyEffect();
}

script fn main() {
    try {
        raise MyEffect();
    } with MyEffect() {
    }
}
