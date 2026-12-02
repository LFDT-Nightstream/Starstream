//! Test the two archived providers against the compiler in a pinned checkout.

#[path = "borrowed_abi_observer/mod.rs"]
mod borrowed_abi;
#[allow(dead_code)]
mod common;

#[tokio::test]
async fn pinned_borrowed_abi_selects_the_matching_branch() -> wasmtime::Result<()> {
    let consumer = include_str!("../../starstream-to-wasm/tests/inputs/if_abi.star");
    let providers = std::env::var("STARSTREAM_BORROWED_ABI_FIXTURES").unwrap();
    let providers = std::path::Path::new(&providers);
    for (scenario, expected) in [("present", 42), ("absent", 0)] {
        let provider =
            std::fs::read_to_string(providers.join(format!("abi-argument-{scenario}.star")))
                .unwrap();
        let observed = borrowed_abi::value(consumer, &provider).await?;
        assert_eq!(observed, expected, "{scenario}");
        println!("{scenario}: {observed}");
    }
    Ok(())
}
