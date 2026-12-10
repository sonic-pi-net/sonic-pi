# SPDX-License-Identifier: AGPL-3.0-or-later
# The runtime's mruby: one gem set, built twice. `host` is the native
# interpreter and mrbc: mrbc compiles the runtime to bytecode, and
# scripts/build-runtime.sh --plain links the library into sp-trace-plain, for
# use with a debugger or a sanitizer. `emscripten` is the library both wasm
# modules link against: the web runtime and the host module (which native
# hosts compile as C).
#
#   MRUBY_CONFIG=runtime/build_config.rb MRUBY_BUILD_DIR=build/mruby rake -C build/mruby-src
#
# build/mruby-src is the submodule with runtime/mruby-patches over it, as scripts/build-runtime.sh makes it.
#
# mruby 4.1's stdlib gembox brings the core Regexp gem. Rational is in for
# logical time, though the runtime may not keep it.
COMMON_GEMS = lambda do |conf|
  conf.gembox "stdlib"
  conf.gembox "stdlib-ext"
  conf.gembox "math"
  conf.gembox "metaprog"          # instance_eval with a string: how a program runs
  conf.gem core: "mruby-rational"
  conf.gem core: "mruby-bigint"
  conf.gem File.expand_path("mrbgems/sonic-pi-core", File.dirname(__FILE__))   # exact float printing
  # Interpreters on different threads compile at the same time: a DAW holds several instances of a plugin, each
  # with its own interpreter on a thread of its own, and every run compiles. mruby keeps the compiler's state for
  # the process unless asked to keep it per thread (runtime/host/sp_instances_check.c holds it to this).
  conf.cc.defines << "MRC_USE_THREAD_LOCAL"
  # mruby looks a method up in a cache before it searches the class and its ancestors. The default cache has 256
  # entries (mruby.h); 4096 is the size of mruby's MRB_HIGH_PROFILE. Over the 34 example pieces, ticks take 0.87
  # times as long with 4096 entries built natively, and 0.92 to 0.96 times in the host module.
  conf.cc.defines << "MRB_METHOD_CACHE_SIZE=4096"
end

MRuby::Build.new("host") do |conf|
  conf.toolchain
  # Every build has the same gems, and no more than the web build. A program can use everything compiled into
  # mruby, so mruby's io gems (File, Dir, IO.popen, sockets, ENV) are left out: with them, code from someone else
  # could read and write files and run commands. The runtime reads no files itself: the host passes it the random
  # tables and sample details (sp_install_table, sp_install_sample; see runtime_host.h). The io gems' classes stay
  # undefined in every build:
  # runtime/host/runtime_host_check.cpp holds a program to finding none of them.
  COMMON_GEMS.call(conf)
  conf.gem core: "mruby-bin-mrbc"
  conf.gem core: "mruby-bin-config"
end

# The mruby the fuzzer runs programs on (scripts/build-fuzz.sh, runtime/fuzz): the gems a program gets in a plugin,
# under ASan and UBSan with libFuzzer's coverage, and with the VM's per-instruction hook so the harness can end a
# program that never would. Only built when asked for.
fuzz_build = lambda do |name, compile, link|
  MRuby::Build.new(name) do |conf|
    conf.toolchain :clang
    COMMON_GEMS.call(conf)
    conf.gem core: "mruby-bin-config"
    conf.cc.defines << "MRB_USE_DEBUG_HOOK"
    conf.cc.flags.concat(compile + %w[-fno-omit-frame-pointer -g -O1])
    conf.linker.flags.concat(link)
  end
end
if ENV["SP_FUZZ"]
  fuzz_build.call("fuzz", %w[-fsanitize=fuzzer-no-link,address,undefined -fno-sanitize-recover=undefined], %w[-fsanitize=address,undefined])
end
# The same without the sanitizers and with clang's line counters, to see what a corpus reaches (scripts/fuzz-coverage.sh).
if ENV["SP_FUZZ_COVERAGE"]
  fuzz_build.call("fuzz-coverage", %w[-fprofile-instr-generate -fcoverage-mapping], %w[-fprofile-instr-generate])
end

# The emscripten target needs Emscripten. Set SP_HOST_ONLY to skip it: scripts/build-runtime.sh --bytecode and
# --plain and scripts/build-fuzz.sh do, so they work on a machine without Emscripten.
unless ENV["SP_HOST_ONLY"]
MRuby::CrossBuild.new("emscripten") do |conf|
  conf.toolchain :emscripten
  COMMON_GEMS.call(conf)
  conf.gem core: "mruby-bin-config"           # a host binary: the flags the wasm link must match
  # wasm32 is a 32-bit target; Sonic Pi needs 64-bit integers (sample
  # frames, NTP seconds), which on 32 bits means unboxed values.
  conf.cc.defines << "MRB_INT64" << "MRB_NO_BOXING"
  conf.cc.flags << "-O2"
  # On Windows, archive libmruby.a with llvm-ar.exe. The toolchain's archiver is emar, which on Windows is emar.bat.
  # Ruby runs a .bat file through cmd.exe, and cmd.exe rejects a command line longer than 8191 characters ("The
  # command line is too long"). The command that archives libmruby.a is about 15000 characters. emar runs llvm-ar
  # with the same arguments, and Ruby starts an .exe with CreateProcess, whose limit is 32767 characters.
  if Gem.win_platform?
    emar = ENV["PATH"].to_s.split(File::PATH_SEPARATOR).map { |d| File.join(d, "emar.bat") }.find { |f| File.exist?(f) }
    llvm_ar = emar && File.expand_path("../bin/llvm-ar.exe", File.dirname(emar))
    conf.archiver.command = llvm_ar if llvm_ar && File.exist?(llvm_ar)
  end
end
end
