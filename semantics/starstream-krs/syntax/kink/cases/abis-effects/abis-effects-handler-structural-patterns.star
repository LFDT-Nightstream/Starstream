
script fn check() {
    try { raise package::Effects::Reply(); }
    with package::Effects::Reply((left, right), Some(value), Box { key, field: nested, same: same }) {
        emit Events::Log(left, nested);
    }
    with Effects::Done() {}
}
