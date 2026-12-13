
token Ticket {
    burn fn discard() -> () {}
    impl Status {
        fn update(previous: (u64, bool), pub next: Option<Result<u64, bool>>,) -> Option<Result<u64, bool>> {
            next
        }
        fn reset() -> () {}
    }
    mint fn issue() {}
    fn helper() {}
}
