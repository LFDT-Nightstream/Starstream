
script fn check() {
    raise package::Effects::Replace((3, false), 4, true,);
    runtime context::Runtime::Apply(2, false, (3, true),);
}
