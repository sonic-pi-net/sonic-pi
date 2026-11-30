// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//! The files the page asks for, from the bundle's page folder (lib.rs serve). Whatever a request's path is, nothing
//! outside the folder is read: the path is percent-decoded, and only a path of plain names is read.
//!
//! The standard library alone, and nothing of the crate's: the fuzz target that holds this to that
//! (fuzz/fuzz_targets/page_files.rs) compiles this file too, without the engine.

use std::path::{Component, Path};

/// What a request's path asks for, relative to the page folder: the path percent-decoded, without its leading
/// slashes, and the page itself (code.html) for none. A path that does not decode to UTF-8 asks for the page.
pub fn asked(path: &str) -> String {
    match percent_decode(path).unwrap_or_default().trim_start_matches('/') {
        "" => "code.html".to_owned(),
        relative => relative.to_owned(),
    }
}

/// The file `relative` names in the page folder `root`. None unless it is a path of plain names: no root, drive,
/// `.` or `..`.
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
