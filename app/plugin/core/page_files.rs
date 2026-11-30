// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//! Maps a page request's path to a file in the bundle's page folder, for serve() in lib.rs. The path is
//! percent-decoded, and read() only reads paths made of plain names, so nothing outside the folder is served.
//!
//! Uses only the standard library and nothing from this crate: fuzz/fuzz_targets/page_files.rs includes this file
//! with #[path] and builds it without the engine.

use std::path::{Component, Path};

/// The request path relative to the page folder: percent-decoded, with leading slashes removed. Returns
/// "code.html" for an empty path, and also for a path that doesn't decode to UTF-8.
pub fn asked(path: &str) -> String {
    match percent_decode(path).unwrap_or_default().trim_start_matches('/') {
        "" => "code.html".to_owned(),
        relative => relative.to_owned(),
    }
}

/// Reads `relative` from the page folder `root`. Returns None unless every component of the path is a plain name
/// (no root, drive, `.` or `..`), or if the read fails.
pub fn read(root: &Path, relative: &str) -> Option<Vec<u8>> {
    let plain = Path::new(relative).components().all(|part| matches!(part, Component::Normal(_)));
    if plain { std::fs::read(root.join(relative)).ok() } else { None }
}

fn percent_decode(path: &str) -> Option<String> {
    let bytes = path.as_bytes();
    let mut out = Vec::with_capacity(bytes.len());
    let mut i = 0;
    while i < bytes.len() {
        if bytes[i] == b'%' {
            out.push(u8::from_str_radix(path.get(i + 1..i + 3)?, 16).ok()?);
            i += 3;
        } else {
            out.push(bytes[i]);
            i += 1;
        }
    }
    String::from_utf8(out).ok()
}
