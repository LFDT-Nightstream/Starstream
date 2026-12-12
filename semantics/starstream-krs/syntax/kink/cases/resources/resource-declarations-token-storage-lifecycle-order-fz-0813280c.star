
token Marker {
    fn ready() {}
    storage {
        indexed let mut supply: u32;
    }
    mint fn create() {
        supply = 3;
    }
    storage {}
    burn fn consume() -> u32 {
        supply
    }
}
