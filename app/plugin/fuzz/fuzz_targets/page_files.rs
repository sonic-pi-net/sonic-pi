// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//! The page's requests (core/page_files.rs, compiled here as it is in the plugin): whatever a request's path is,
//! nothing outside the page folder is read. The folder is a real one, in a bundle in a directory of its own, with a
//! file beside it in the bundle and one above the bundle; every file says its own name. A path the fuzzer makes is
//! asked for as the plugin asks (lib.rs serve), and what comes back must be a file of the page folder's.
#![no_main]

use libfuzzer_sys::fuzz_target;
use std::fs;
use std::path::PathBuf;
use std::sync::OnceLock;

#[path = "../../core/page_files.rs"]
mod page_files;

/// The page folder's files, by their path in it; each holds its own path.
const PAGE: &[&str] = &["code.html", "lib/main.js", "lib/deep/style.css", "%41.txt", "a b.txt"];
/// Outside the page folder: beside it in the bundle, and above the bundle.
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
        // the input stays out of the message: the log of a public repository's job is public (run-fuzzer.sh)
        assert!(PAGE.iter().any(|file| file.as_bytes() == bytes), "a request read a file outside the page folder");
    }
});
