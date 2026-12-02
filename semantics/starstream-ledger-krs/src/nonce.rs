//! Signer nonce checks after the envelope has been authenticated.

use crate::reference::ValidDigest;
use k::builtin::{Bool, Bytes, Int, List, Map, list, map, set, string};

#[k::function(partial, internal)]
pub fn NonceCoverage(
    signers: k::Term<List<Bytes>>, nonces: k::Term<Map<Bytes, Int>>,
) -> k::Term<string::String> {
    if set::size(set::difference(map::keys(nonces), set::from_list(signers))) != 0 {
        "nonce-unsigned"
    } else if set::size(set::difference(set::from_list(signers), map::keys(nonces))) != 0 {
        "nonce-missing"
    } else {
        NonceWidths(signers, nonces, 0)
    }
}

#[k::function(partial)]
fn NonceWidths(
    signers: k::Term<List<Bytes>>, nonces: k::Term<Map<Bytes, Int>>, index: k::Term<Int>,
) -> k::Term<string::String>;

k::equations! {
    for NonceWidths;
    #[k::requires(index == list::size(signers))]
    all_widths_valid: (signers, _, index) => "";
    #[k::requires(index < list::size(signers))]
    check_signer_width: (signers, nonces, index) => CheckNonceWidth(signers, nonces, index, list::get(signers, index));
}

#[k::function(partial)]
fn CheckNonceWidth(
    signers: k::Term<List<Bytes>>, nonces: k::Term<Map<Bytes, Int>>, index: k::Term<Int>, signer: k::Term<Bytes>,
) -> k::Term<string::String> {
    if !ValidDigest(signer) { "invalid-signer-key" }
    else if !ValidNonce(map::get(nonces, signer)) { "invalid-nonce" }
    else { NonceWidths(signers, nonces, index + 1) }
}

#[k::function(total)]
fn ValidNonce(nonce: k::Term<Int>) -> k::Term<Bool> {
    nonce >= 0 && nonce <= 18_446_744_073_709_551_615
}

#[k::function(partial, internal)]
pub fn NonceFreshness(
    signers: k::Term<List<Bytes>>, nonces: k::Term<Map<Bytes, Int>>,
    previous: k::Term<Map<Bytes, Int>>, index: k::Term<Int>,
) -> k::Term<string::String>;

k::equations! {
    for NonceFreshness;
    #[k::requires(index == list::size(signers))]
    all_nonces_fresh: (signers, _, _, index) => "";
    #[k::requires(index < list::size(signers))]
    compare_account_nonce: (signers, nonces, previous, index) =>
        CheckFreshNonce(signers, nonces, previous, index, list::get(signers, index));
}

#[k::function(partial)]
fn CheckFreshNonce(
    signers: k::Term<List<Bytes>>, nonces: k::Term<Map<Bytes, Int>>, previous: k::Term<Map<Bytes, Int>>,
    index: k::Term<Int>, signer: k::Term<Bytes>,
) -> k::Term<string::String> {
    if map::get(nonces, signer) <= map::get_or_default(previous, signer, 0) { "nonce-too-low" }
    else { NonceFreshness(signers, nonces, previous, index + 1) }
}
