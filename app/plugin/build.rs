// SPDX-License-Identifier: AGPL-3.0-or-later
// Copyright (c) 2026 Sam Aaron
//! The C and C++ beside the Rust: the VST3 shell, the Audio Unit's, the AppKit (or Win32) glue, and
//! SuperSonic's front, compiled with exactly the flags Clockwork was (its
//! layout constants are compile-time, and a front built with others reads
//! the engine's memory wrong).
use std::path::{Path, PathBuf};
use std::sync::Mutex;

/// One entry for each source file that the cc builds in this script compile, with the compiler's arguments. main()
/// writes the list to `$OUT_DIR/compile_commands.json`, in the format of CMake's compilation database.
/// scripts/sbom.mjs reads it, with CMake's compile_commands.json for the engine, to check that every compiled file
/// and include directory belongs to a component in the SBOM's lists.
static COMPILED: Mutex<Vec<serde_json::Value>> = Mutex::new(Vec::new());

/// Compiles `b` into the static library `lib`, and adds an entry to COMPILED for each of its files.
fn compile(b: &cc::Build, lib: &str) {
    let tool = b.try_get_compiler().expect("cc found no compiler");
    let dir = std::env::var("CARGO_MANIFEST_DIR").unwrap();
    let mut compiled = COMPILED.lock().unwrap();
    for file in b.get_files() {
        let mut arguments = vec![tool.path().display().to_string()];
        arguments.extend(tool.args().iter().map(|a| a.to_string_lossy().into_owned()));
        arguments.extend(["-c".to_owned(), file.display().to_string()]);
        compiled.push(serde_json::json!({ "directory": dir, "file": file.display().to_string(), "arguments": arguments, "output": lib }));
    }
    drop(compiled);
    b.compile(lib);
}

/// Building for Windows with MSVC: cl's flags, not clang's, and Windows' libraries in place of Apple's frameworks.
fn msvc() -> bool {
    std::env::var("CARGO_CFG_TARGET_ENV").as_deref() == Ok("msvc")
}

fn macos() -> bool {
    std::env::var("CARGO_CFG_TARGET_OS").as_deref() == Ok("macos")
}

/// Only the entry points are exported (clang's -fvisibility=hidden); MSVC exports nothing it is not told to.
fn hidden(b: &mut cc::Build) -> &mut cc::Build {
    if !msvc() {
        b.flag("-fvisibility=hidden");
    }
    b
}

/// Sets the C standard for aubio's sources. cl has no c99 mode, so it compiles them as C11.
fn c_std<'a>(b: &'a mut cc::Build, std: &str) -> &'a mut cc::Build {
    b.std(if msvc() { "c11" } else { std })
}

fn main() {
    require_sandboxed_engine();
    for file in ["vst3/shell.cpp", "au/shell.mm", "core/plugin.cpp", "core/plugin.h", "core/mac.mm", "core/win.cpp"] {
        println!("cargo:rerun-if-changed={file}");
    }
    println!("cargo:rerun-if-env-changed=VST3_PLUGINTERFACES_INCLUDE_DIR");

    let manifest = PathBuf::from(std::env::var("CARGO_MANIFEST_DIR").unwrap());
    let vst3 = std::env::var("VST3_PLUGINTERFACES_INCLUDE_DIR")
        .map(PathBuf::from)
        .unwrap_or_else(|_| manifest.join("target/vst3_pluginterfaces"));
    assert!(
        vst3.join("pluginterfaces/base/funknown.h").is_file(),
        "no VST3 pluginterfaces at {}: scripts/build.sh fetches them, or set VST3_PLUGINTERFACES_INCLUDE_DIR",
        vst3.display()
    );

    let mut shell = cc::Build::new();
    hidden(&mut shell)
        .cpp(true)
        .std("c++17")
        .include(&vst3)
        .include("core")
        // the version a host is told is this crate's (Cargo.toml), as the bundle's Info.plist is (scripts/build.sh)
        .define("SONIC_PI_PLUGIN_VERSION", Some(format!("\"{}\"", std::env::var("CARGO_PKG_VERSION").unwrap()).as_str()))
        .file("vst3/shell.cpp")
        .file("core/plugin.cpp");
    // the shell's second plugin, Sonic Pi Tap, is built where Clockwork has MIDI outlets (clockwork_embed.h)
    if midi_outlets() {
        let clockwork = PathBuf::from(std::env::var("CLOCKWORK_SYS_SOURCE").unwrap()).join("clockwork/src");
        shell.define("SP_MIDI_OUTLETS", None).include(clockwork);
    }
    compile(&shell, "sp_shell");

    if macos() {
        compile(
            cc::Build::new()
                .cpp(true)
                .std("c++17")
                .flag("-fobjc-arc")
                .flag("-fvisibility=hidden")
                .file("core/mac.mm"),
            "sp_mac",
        );
        // the Audio Unit, for the hosts that take no VST3: compiled without ARC (it makes its classes by hand)
        compile(
            cc::Build::new()
                .cpp(true)
                .std("c++17")
                .flag("-fvisibility=hidden")
                .include("core")
                .file("au/shell.mm"),
            "sp_au",
        );
        println!("cargo:rustc-link-lib=framework=AppKit");
        println!("cargo:rustc-link-lib=framework=AudioToolbox");
        // UTType, for the kinds of file the page's Open dialog shows (core/mac.mm)
        println!("cargo:rustc-link-lib=framework=UniformTypeIdentifiers");
    } else {
        compile(cc::Build::new().cpp(true).std("c++17").file("core/win.cpp"), "sp_win");
        println!("cargo:rustc-link-lib=dylib=user32");
        // ShellExecuteW, for the notice's button (core/win.cpp)
        println!("cargo:rustc-link-lib=dylib=shell32");
        // CoCreateInstance and CoTaskMemFree, for the Save dialog (core/win.cpp)
        println!("cargo:rustc-link-lib=dylib=ole32");
    }

    let flags = front();
    runtime(&flags);

    // Write COMPILED to compile_commands.json, and the path of the engine's CMake build (clockwork-sys sets
    // DEP_CLOCKWORK_BUILD_DIR) to engine-build-dir.txt. scripts/sbom.mjs reads compile_commands.json and
    // CMakeCache.txt from that build as well.
    let out = PathBuf::from(std::env::var("OUT_DIR").unwrap());
    let compiled = COMPILED.lock().unwrap();
    let write = |name: &str, text: String| std::fs::write(out.join(name), text).unwrap_or_else(|e| panic!("{}: {e}", out.join(name).display()));
    write("compile_commands.json", serde_json::to_string_pretty(&*compiled).unwrap());
    write("engine-build-dir.txt", std::env::var("DEP_CLOCKWORK_BUILD_DIR").unwrap());
}

/// SuperSonic's front (front/), behind its C API: the file verbs, answered by
/// reading and writing the files on the front's own thread. Returns the
/// flags Clockwork was compiled with, for everything else that reads its
/// headers.
fn front() -> Vec<String> {
    let supersonic = std::env::var_os("CLOCKWORK_SYS_SOURCE")
        .map(PathBuf::from)
        .expect("CLOCKWORK_SYS_SOURCE names SuperSonic's tree (.cargo/config.toml)");
    let flags = clockwork_flags(&engine_build());
    let front = supersonic.join("front");
    let sources = ["supersonic_commands.cpp", "supersonic_commands_api.cpp", "Recorder.cpp"];
    for s in sources {
        println!("cargo:rerun-if-changed={}", front.join(s).display());
    }
    let version = std::fs::read_to_string(supersonic.join("CMakeLists.txt"))
        .ok()
        .and_then(|text| {
            let at = text.find("project(SuperSonic")?;
            let rest = &text[at..];
            let v = rest.find("VERSION ")? + "VERSION ".len();
            Some(rest[v..].split_whitespace().next()?.to_owned())
        })
        .unwrap_or_else(|| "unknown".into());

    let mut b = cc::Build::new();
    hidden(&mut b)
        .cpp(true)
        .std("c++20")
        .define("SUPERSONIC_VERSION_STRING", format!("\"{version}\"").as_str())
        .include(&front)
        .include(supersonic.join("dsp/scsynth"))
        .include(supersonic.join("clockwork/src/comms"));
    for flag in &flags {
        b.flag(flag);
    }
    for s in sources {
        b.file(front.join(s));
    }
    compile(&b, "supersonic_front");
    let mut flags = flags;
    flags.push(format!("-I{}", front.display()));
    flags.push(format!("-I{}", supersonic.join("clockwork/src").display()));
    flags.push(format!("-DSUPERSONIC_VERSION_STRING=\"{version}\""));
    flags
}

/// Compiles the language runtime. The host module is the runtime and mruby compiled to WebAssembly and translated to
/// C by wasm2c (app/web/scripts/build-runtime.sh --module generates it), so no native mruby is linked and mruby
/// reads and writes only the module's memory. That C is the same for every platform and architecture. Also compiles
/// sp_module.c and RuntimeHost (app/web/runtime/host), which call the module, and core/instance.cpp, which connects
/// RuntimeHost to the engine.
fn runtime(clockwork: &[String]) {
    println!("cargo:rerun-if-changed=core/instance.cpp");
    println!("cargo:rerun-if-changed=core/instance.h");
    println!("cargo:rerun-if-changed=core/sound_files.cpp");
    println!("cargo:rerun-if-env-changed=SONIC_PI_WEB_ROOT");
    let manifest = PathBuf::from(std::env::var("CARGO_MANIFEST_DIR").unwrap());
    let web = std::env::var("SONIC_PI_WEB_ROOT")
        .map(PathBuf::from)
        .unwrap_or_else(|_| manifest.join("../web"));
    let host = web.join("runtime/host");
    let module = web.join("build/runtime/module");
    let module_rt = module.join("wasm-rt");
    let mut generated: Vec<PathBuf> = std::fs::read_dir(&module)
        .map(|dir| {
            dir.flatten()
                .map(|e| e.path())
                .filter(|p| {
                    let name = p.file_name().and_then(|n| n.to_str()).unwrap_or("");
                    name.starts_with("sp_module_gen_") && name.ends_with(".c")
                })
                .collect()
        })
        .unwrap_or_default();
    generated.sort();
    assert!(
        !generated.is_empty(),
        "no host module under {}: run scripts/build-runtime.sh --module there, or copy build/runtime/module from a machine that has built it",
        web.display()
    );
    // The wasm2c runtime (wasm-rt.h and its sources), which the generated C needs. build-runtime.sh --module copies
    // it into this folder from the WABT checkout that generated the C.
    assert!(
        module_rt.join("wasm-rt.h").is_file(),
        "no wasm2c runtime in {}: this host module was built by an older scripts/build-runtime.sh --module; run it again",
        module_rt.display()
    );
    // A binary can hold only one copy of the wasm2c runtime. Clockwork's clockwork_sandboxed library provides it for
    // the engine module, and the mruby module uses that copy, so sp_module_rt.c is not compiled here (the runtime's
    // checks in app/web, which have no engine, compile it). The mruby module's C must then come from the same WABT as
    // the engine module's, and same_wasm_runtime() stops the build if it does not.
    same_wasm_runtime(&module_rt, &engine_wasm_runtime(&engine_build()));
    let seam = [host.join("sp_module.c"), host.join("sp_thread.c")];
    // The four WASI imports that every Emscripten module has can also be defined only once. Clockwork defines them
    // (clockwork/src/sandbox/sandbox_imports.h), and sp_module.c is compiled with SP_SHARED_IMPORTS so that it uses
    // Clockwork's struct instead of defining a second one.
    let shared_imports = PathBuf::from(std::env::var("CLOCKWORK_SYS_SOURCE").expect("CLOCKWORK_SYS_SOURCE")).join("clockwork/src/sandbox");
    for f in generated.iter().chain(&seam) {
        println!("cargo:rerun-if-changed={}", f.display());
    }
    for f in ["sp_module_config.h", "sp_host.h", "sp_thread.h"] {
        println!("cargo:rerun-if-changed={}", host.join(f).display());
    }

    // sp_module_config.h holds the wasm2c settings and the module's C includes it first, so we pass no defines for
    // them here. Always optimise, whatever the cargo profile: SP_MODULE_CALL_DEPTH nested calls must fit the
    // runtime thread's stack, which they do with optimised stack frames. Unoptimised frames are many times larger.
    let mut c = cc::Build::new();
    hidden(&mut c)
        .include(&module)
        .include(&module_rt)
        .include(&host)
        .opt_level(2)
        .warnings(false);
    // gcc and clang compile the module's C as gnu11. cl gets no /std flag. With /std:c11, wasm-rt.h declares
    // wasm_rt_shared_memory_t, and cl rejects its _Atomic members (error C2061) unless /experimental:c11atomics is
    // passed too. Without /std, wasm-rt.h leaves that type out. Only a module with threads uses it, and this module
    // has none. WABT's tests compile wasm2c output for modules without threads the same way
    // (test/run-spec-wasm2c.py).
    if msvc() {
        c.flag("/bigobj");
    } else {
        c.std("gnu11");
    }
    c.define("SP_SHARED_IMPORTS", None).include(&shared_imports);
    c.files(&generated).files(&seam);
    compile(&c, "sp_runtime");

    // aubio's onset detector, as Sonic Pi vendors it: its own file readers (io/) left out
    let aubio = web.join("../external/aubio-0.4.9/src");
    let mut a = cc::Build::new();
    c_std(hidden(&mut a), "c99").include(&aubio).warnings(false);
    if msvc() {
        a.define("_CRT_SECURE_NO_WARNINGS", "1");
    }
    for d in ["HAVE_STDLIB_H", "HAVE_STDIO_H", "HAVE_MATH_H", "HAVE_STRING_H", "HAVE_LIMITS_H", "HAVE_STDARG_H", "HAVE_ERRNO_H", "HAVE_C99_VARARGS_MACROS"] {
        a.define(d, "1");
    }
    let mut stack = vec![aubio.clone()];
    while let Some(dir) = stack.pop() {
        for e in std::fs::read_dir(&dir).expect("aubio's sources").flatten() {
            let p = e.path();
            if p.is_dir() {
                if p.file_name().is_some_and(|n| n != "io") {
                    stack.push(p);
                }
            } else if p.extension().is_some_and(|x| x == "c") && p.file_name().is_some_and(|n| n != "windll.c") {
                a.file(p);
            }
        }
    }
    compile(&a, "aubio_onset");

    let mut x = cc::Build::new();
    hidden(&mut x)
        .cpp(true)
        .std("c++20")
        .include(&host)
        .include(&aubio);
    for f in clockwork {
        x.flag(f);
    }
    for f in ["runtime_host.cpp", "files.cpp", "osc_codec.cpp"] {
        println!("cargo:rerun-if-changed={}", host.join(f).display());
        x.file(host.join(f));
    }
    // oscpack, which the front and the codec read and write OSC with
    let supersonic = PathBuf::from(std::env::var("CLOCKWORK_SYS_SOURCE").unwrap());
    let oscpack = supersonic.join("clockwork/src/vendor/oscpack/osc");
    for f in ["OscOutboundPacketStream.cpp", "OscReceivedElements.cpp", "OscTypes.cpp"] {
        x.file(oscpack.join(f));
    }
    x.file("core/sound_files.cpp").file("core/instance.cpp");
    // An instance hands Clockwork's MIDI outlets what it sends, where Clockwork has them.
    println!("cargo::rustc-check-cfg=cfg(sp_midi_outlets)");
    if midi_outlets() {
        println!("cargo:rustc-cfg=sp_midi_outlets");
        x.define("SP_MIDI_OUTLETS", None);
    }
    compile(&x, "sp_instance");

    // aubio's vector maths, on Apple platforms
    if macos() {
        println!("cargo:rustc-link-lib=framework=Accelerate");
    }
}

/// Whether the Clockwork being built against has MIDI outlets (clockwork_embed.h).
fn midi_outlets() -> bool {
    let header = PathBuf::from(std::env::var("CLOCKWORK_SYS_SOURCE").unwrap()).join("clockwork/src/clockwork_embed.h");
    println!("cargo:rerun-if-changed={}", header.display());
    std::fs::read_to_string(&header).is_ok_and(|text| text.contains("clockwork_midi_outlet_join"))
}

/// Panics unless clockwork-sys built Clockwork's sandboxed library (DEP_CLOCKWORK_SANDBOXED=1). It builds that
/// library when CLOCKWORK_SYS_CMAKE_ARGS sets -DCLOCKWORK_SANDBOX_DIR to the engine module's folder, which
/// scripts/engine-module.sh does (scripts/build.sh sources it; scripts/build-windows.ps1 takes -EngineModule).
fn require_sandboxed_engine() {
    println!("cargo:rerun-if-env-changed=DEP_CLOCKWORK_SANDBOXED");
    assert!(
        std::env::var("DEP_CLOCKWORK_SANDBOXED").as_deref() == Ok("1"),
        "the engine was built without its sandbox module. On macOS run `source scripts/engine-module.sh` before \
         cargo, or build with scripts/build.sh. On Windows build with scripts\\build-windows.ps1 -EngineModule <folder>."
    );
}

/// The folder of the engine's CMake build, which clockwork-sys names in DEP_CLOCKWORK_BUILD_DIR.
fn engine_build() -> PathBuf {
    PathBuf::from(std::env::var("DEP_CLOCKWORK_BUILD_DIR").expect("clockwork-sys says where it built"))
}

/// The entries of the engine build's compile_commands.json (CMAKE_EXPORT_COMPILE_COMMANDS): one for each file
/// CMake compiled, with the compiler's arguments.
fn compile_commands(build: &Path) -> Vec<serde_json::Value> {
    let path = build.join("compile_commands.json");
    let text = std::fs::read_to_string(&path).unwrap_or_else(|e| panic!("{}: {e}", path.display()));
    match serde_json::from_str(&text).expect("compile_commands.json") {
        serde_json::Value::Array(all) => all,
        _ => panic!("{}: not a list of entries", path.display()),
    }
}

/// The folder of the wasm2c runtime that Clockwork compiled into its sandboxed library: the folder of the
/// wasm-rt-impl.c in the engine build's compile_commands.json.
fn engine_wasm_runtime(build: &Path) -> PathBuf {
    let commands = compile_commands(build);
    commands
        .iter()
        .filter_map(|e| e["file"].as_str().map(Path::new))
        .find(|f| f.file_name().is_some_and(|n| n == "wasm-rt-impl.c"))
        .and_then(Path::parent)
        .map(Path::to_path_buf)
        .expect("the wasm2c runtime (wasm-rt-impl.c) in the engine build's compile_commands.json")
}

/// Panics unless the files named wasm-rt* in `ours` and in `engine` are the same files with the same bytes. `ours`
/// is the wasm2c runtime the host module's C was generated with (build-runtime.sh --module copies it there from its
/// WABT), and `engine` is the one Clockwork compiled for the engine module, which the host module's C is linked with
/// (see runtime()). The runtime and the C that calls it must come from the same WABT: from different versions they
/// can disagree on the layout of the structs they share, and the build would succeed and nothing would show it.
fn same_wasm_runtime(ours: &Path, engine: &Path) {
    let names = |dir: &Path| -> std::collections::BTreeSet<std::ffi::OsString> {
        println!("cargo:rerun-if-changed={}", dir.display());
        std::fs::read_dir(dir)
            .unwrap_or_else(|e| panic!("{}: {e}", dir.display()))
            .flatten()
            .map(|e| e.file_name())
            .filter(|n| n.to_string_lossy().starts_with("wasm-rt"))
            .collect()
    };
    let differ: Vec<String> = names(ours)
        .union(&names(engine))
        .filter(|n| std::fs::read(ours.join(n)).ok() != std::fs::read(engine.join(n)).ok())
        .map(|n| n.to_string_lossy().into_owned())
        .collect();
    assert!(
        differ.is_empty(),
        "the host module's wasm2c runtime ({}) is not the engine module's ({}). Files that differ: {}. The plugin \
         links the engine's copy for both modules, so both must be generated by the same WABT. Pin \
         app/web/runtime/wabt and Clockwork's external/fetch-wabt.cmake to the same commit, then build the module \
         that was made with the other WABT again (app/web/scripts/build-runtime.sh --module, or SuperSonic's \
         scripts/build-sandbox-module.sh).",
        ours.display(),
        engine.display(),
        differ.join(", ")
    );
}

/// The -D and -I flags Clockwork's own sources were compiled with, read from
/// the build's compile_commands.json.
fn clockwork_flags(build: &Path) -> Vec<String> {
    // compile_commands.json has two entries for the embed source, one for each of Clockwork's libraries (native
    // and sandboxed). Take the flags from the entry of clockwork_sandboxed, the library the plugin links.
    let commands = compile_commands(build);
    let entry = commands
        .iter()
        .find(|e| {
            e["file"].as_str().is_some_and(|f| f.ends_with("src/embed/clockwork_embed.cpp"))
                && e["output"].as_str().is_some_and(|o| o.contains("clockwork_sandboxed"))
        })
        .expect("Clockwork's embed source in compile_commands.json");
    let words: Vec<String> = match entry["arguments"].as_array() {
        Some(args) => args.iter().filter_map(|a| a.as_str().map(str::to_owned)).collect(),
        None => split_command(entry["command"].as_str().unwrap_or(""), msvc()),
    };
    let mut flags = Vec::new();
    let mut words = words.into_iter();
    while let Some(w) = words.next() {
        if w.starts_with("-D") || w.starts_with("-I") {
            flags.push(w);
        } else if let Some(rest) = w.strip_prefix("/D").or_else(|| w.strip_prefix("/I")) {
            // cl's own spelling, which CMake uses for some (/DWIN32, /DNDEBUG)
            flags.push(format!("-{}{rest}", &w[1..2]));
        } else if let Some(dir) = w.strip_prefix("-external:I").or_else(|| w.strip_prefix("/external:I")) {
            // cl's -isystem
            flags.push(format!("-I{dir}"));
        } else if w == "-isystem" {
            if let Some(dir) = words.next() {
                flags.push("-isystem".into());
                flags.push(dir);
            }
        }
    }
    flags
}

/// A shell command line as the words a shell would make of it: spaces split,
/// double quotes group, a backslash takes the next character as it is. On
/// Windows (`windows`) a backslash is a path's separator, and only a quote
/// after one is taken as it is.
fn split_command(line: &str, windows: bool) -> Vec<String> {
    let mut words = Vec::new();
    let mut word = String::new();
    let mut started = false;
    let mut quoted = false;
    let mut chars = line.chars();
    while let Some(c) = chars.next() {
        match c {
            '\\' if windows => {
                if chars.clone().next() == Some('"') {
                    word.push('"');
                    chars.next();
                } else {
                    word.push('\\');
                }
                started = true;
            }
            '\\' => {
                if let Some(n) = chars.next() {
                    word.push(n);
                    started = true;
                }
            }
            '"' => {
                quoted = !quoted;
                started = true;
            }
            c if c.is_whitespace() && !quoted => {
                if started {
                    words.push(std::mem::take(&mut word));
                    started = false;
                }
            }
            c => {
                word.push(c);
                started = true;
            }
        }
    }
    if started {
        words.push(word);
    }
    words
}
