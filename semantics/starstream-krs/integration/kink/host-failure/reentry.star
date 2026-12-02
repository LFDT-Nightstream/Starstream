abi Hooks {
    effect Keep();
    effect Reject();
    event Reached();
}

script fn fail_under_handler() {
    try {
        raise Reject();
    } with Keep() {
        emit Reached();
    }
}

script fn probe() {
    raise Keep();
}

script fn healthy() {
    emit Reached();
}
