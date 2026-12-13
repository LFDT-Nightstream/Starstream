
script fn check() {
    try {
        try { raise Effects::Reply(); } with Effects::Reply() { 3 }
    } with Effects::Done() {}
    emit Events::Done();
}
