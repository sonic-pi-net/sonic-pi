// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//! libFuzzer target for page_files::asked() and page_files::read() (core/page_files.rs), which serve() in lib.rs uses
//! to map a page request's path to a file in the bundle's page folder. This file includes core/page_files.rs with
//! #[path], so the target needs no engine. The harness builds a real folder tree in the temp directory: a page folder
//! inside a bundle folder, plus one file next to the page folder and one above the bundle. Each file contains its
//! own path. For any request path, panics if read() returns the contents of a file outside the page folder.
#![no_main]

use libfuzzer_sys::fuzz_target;
use std::fs;
use std::path::PathBuf;
use std::sync::OnceLock;

#[path = "../../core/page_files.rs"]
mod page_files;

/// Files in the page folder, by path relative to it. Each file contains its own path.
const PAGE: &[&str] = &["code.html", "lib/main.js", "lib/deep/style.css", "%41.txt", "a b.txt"];
/// Files outside the page folder: one next to it in the bundle, one above the bundle.
const OUTSIDE: &[&str] = &["bundle/beside.txt", "above.txt"];

fn page_folder() -> &'static PathBuf {
    static FOLDER: OnceLock<PathBuf> = OnceLock::new();
    FOLDER.get_or_init(|| {
        let top = std::env::temp_dir().join("sonic-pi-plugin-fuzz-page-files");
        let folder = top.join("bundle/page");
        let put = |path: PathBuf, text: &str| {
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            fs::write(path, text).unwrap();
        };
        for file in PAGE {
            put(folder.join(file), file);
        }
        for file in OUTSIDE {
            put(top.join(file), &format!("outside: {file}"));
        }
        folder
    })
}

fuzz_target!(|data: &[u8]| {
    let Ok(path) = std::str::from_utf8(data) else { return };
    let relative = page_files::asked(path);
    if let Some(bytes) = page_files::read(page_folder(), &relative) {
        // no input in the message: CI logs are public (see run-fuzzer.sh)
        assert!(PAGE.iter().any(|file| file.as_bytes() == bytes), "a request read a file outside the page folder");
    }
});
