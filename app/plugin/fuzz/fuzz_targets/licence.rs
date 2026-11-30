// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//! A licence as anyone may paste one, or leave in the file the plugin keeps its licence in: any text, through
//! `read` (licence/src/lib.rs) and what is asked of a licence after it. Nothing panics, and nothing is a licence
//! but what was signed: the only licence signed with the key held here is the test hosts' (test/test-licence.txt,
//! signed with the test key, core/licence.rs), so any text `read` takes is that licence, field for field.
#![no_main]

use ed25519_dalek::SigningKey;
use libfuzzer_sys::fuzz_target;
use sonic_pi_licence::{Licence, PRODUCT, PublicKey, read, revocation_mark, version_of};
use std::sync::OnceLock;

/// The test key: its private half is 32 bytes of 42, and licences name it 255.
fn keys() -> &'static [PublicKey] {
    static KEYS: OnceLock<[PublicKey; 1]> = OnceLock::new();
    KEYS.get_or_init(|| [PublicKey { number: 255, bytes: SigningKey::from_bytes(&[42; 32]).verifying_key().to_bytes() }])
}

fn signed() -> &'static Licence {
    static SIGNED: OnceLock<Licence> = OnceLock::new();
    SIGNED.get_or_init(|| read(include_str!("../../test/test-licence.txt"), keys()).expect("the test hosts' licence, signed with the test key"))
}

fuzz_target!(|data: &[u8]| {
    let Ok(text) = std::str::from_utf8(data) else { return };
    // a version as the VERSION file says one, and a revocation list, as the plugin reads them
    let version = version_of(text);
    let revoked: Vec<&str> = text.lines().collect();
    let _ = revocation_mark(text);
    if let Ok(licence) = read(text, keys()) {
        // the input stays out of the message: the log of a public repository's job is public (run-fuzzer.sh)
        assert!(&licence == signed(), "a licence nobody signed was taken");
        let _ = licence.covers(PRODUCT, version.unwrap_or((5, 0)), &revoked);
    }
});
