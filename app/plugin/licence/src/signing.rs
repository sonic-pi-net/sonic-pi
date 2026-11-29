// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//! Signing, for the tests alone. The crate signs nothing (lib.rs text_of): a test signs the licences it checks with
//! keys of its own, as the shop's tool signs with the real ones.

use crate::{text_of, Licence, PublicKey};
use ed25519_dalek::{Signer, SigningKey};

/// The licence as text, signed with `private`.
pub fn sign(licence: &Licence, private: &[u8; 32]) -> String {
    text_of(licence, |bytes| SigningKey::from_bytes(private).sign(bytes).to_bytes())
}

/// The public half of `private`, under the number licences name it by.
pub fn public_key_of(private: &[u8; 32], number: u8) -> PublicKey {
    PublicKey { number, bytes: SigningKey::from_bytes(private).verifying_key().to_bytes() }
}
