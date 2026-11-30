// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//! libFuzzer target for sonic_pi_licence::read() (licence/src/lib.rs), which the plugin runs on a licence the user
//! pastes and on the licence file it keeps. Runs read() on any UTF-8 text, plus version_of(), revocation_mark() and
//! Licence::covers(). Panics if read() accepts any licence other than test/test-licence.txt's: that is the only
//! licence signed with the test key the harness passes to read(), so accepting anything else would mean a forged
//! or altered licence got through.
#![no_main]

use ed25519_dalek::SigningKey;
use libfuzzer_sys::fuzz_target;
use sonic_pi_licence::{Licence, PRODUCT, PublicKey, read, revocation_mark, version_of};
use std::sync::OnceLock;

/// The test key from core/licence.rs: private half 32 bytes of 42, key number 255.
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
    // also parse the text as a VERSION file and as a revocation list, as core/licence.rs does
    let version = version_of(text);
    let revoked: Vec<&str> = text.lines().collect();
    let _ = revocation_mark(text);
    if let Ok(licence) = read(text, keys()) {
        // no input in the message: CI logs are public (see run-fuzzer.sh)
        assert!(&licence == signed(), "a licence nobody signed was taken");
        let _ = licence.covers(PRODUCT, version.unwrap_or((5, 0)), &revoked);
    }
});
