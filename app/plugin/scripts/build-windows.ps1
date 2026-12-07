# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (c) 2026 Sam Aaron
#
# Builds "Sonic Pi.vst3" for Windows, as scripts/build.sh does for the Mac: the plugin for x64 and for arm64 in
# one bundle (VST3's own layout for that: Contents\x86_64-win and Contents\arm64-win, one Contents\Resources),
# the web GUI it shows, and Sonic Pi's synthdefs, samples and random tables.
#
#   scripts\build-windows.ps1 [-Arch x64,arm64] [-Test] [-NoticeCheck] [-Sign <thumbprint> | -AzureSign] [-Zip] [-Installer] [-Install]
#
# -Arch       the architectures to build (both by default, as a release is)
# -Test       runs the library's unit tests and the offline tests (test/offline.rs) for each architecture built that
#             this machine can run: x64 Windows can't run arm64 code, and Arm64 Windows can run x64 code
# -NoticeCheck  checks the notice the editor shows in place of its page when the page can't be shown (core\lib.rs
#             notice, core\win.cpp), for each architecture built that this machine can run. It builds the test host
#             (test\host_win.cpp) and opens the bundle's editor in it twice: with no WebView2 to be found, and from a
#             copy of the bundle without its page folder. Each time it checks what the host's window holds: the
#             notice, filling the window, with the reason and the button that shows the log, and no web view. A user
#             only sees the notice when something is wrong with their machine or their copy of the plugin, so
#             nothing else would tell us if it stopped working. The checks read the windows, the notice's text and
#             the plugin's log. None measures time or sound, so a slow machine gives the same result. Each run
#             opens one window for a few seconds.
# -Sign       signs each binary with this code-signing certificate (its SHA-1 thumbprint, from the user's or the
#             machine's certificate store) and a timestamp, so it loads where Smart App Control is on; and the
#             installer and its uninstaller, with -Installer
# -AzureSign  signs the same files as Sonic Pi Ltd with Azure Artifact Signing (scripts\sign-azure.ps1), as a release
#             built in CI is: ARTIFACT_SIGNING_ENDPOINT, _ACCOUNT and _PROFILE name the account and profile, and Azure's
#             sign-in of the moment signs
# -Zip        zips the bundle as dist\Sonic-Pi-Plugin-<version>-windows.zip
# -Installer  builds dist\Sonic-Pi-Plugin-<version>-windows-setup.exe from scripts\installer-windows.iss, which
#             installs the bundle in Common Files\VST3 (needs Inno Setup 6.3 or later: winget install JRSoftware.InnoSetup)
# -Install    copies the bundle to C:\Program Files\Common Files\VST3 (run from an elevated shell)
#
# Needs: Visual Studio 2022 or later with the MSVC tools for both architectures; CMake and Ninja; rustup with
# the aarch64-pc-windows-msvc and x86_64-pc-windows-msvc targets; Ruby with rake; Git for Windows (its bash runs
# the web's shell scripts); Node 22; and Sonic Pi's submodules (app/external/supersonic, and
# app/web/runtime/mruby and app/web/runtime/wabt when this script builds the host module).
# SuperSonic's client is built from app/external/supersonic, which needs `npm ci` there once, and clockwork's
# browser subsystems (clockwork/scripts/build-web-subsystems.sh: a nightly Rust with wasm32-unknown-unknown, and
# wasm-bindgen) built once. SUPERSONIC_DIST names a whole SuperSonic web build to use instead.
#
# And Emscripten 4.0.14 (the version the web's wasm is built with, .github/workflows/web.yml), for the share link's
# codec, sp_share.mjs and sp_share.wasm, the one part of the page's wasm a plugin keeps: built here from
# app\sharelink (app/web's scripts/build-runtime.sh --share) into app\web\build\runtime. From emsdk, which is found
# by emcc on PATH, by EMSDK, or in %USERPROFILE%\emsdk:
#   git clone https://github.com/emscripten-core/emsdk.git %USERPROFILE%\emsdk
#   cd %USERPROFILE%\emsdk
#   set EMSDK_ARCH=x86_64                (on Arm64 Windows only: emsdk has no Arm64 build for Windows, the x64 one runs)
#   emsdk install 4.0.14 && emsdk activate 4.0.14
# Without Emscripten the codec is taken as it is from app\web\build\runtime, or from the folder SP_SHARE_DIR names
# (which is used in place of building it, when set): the `sp_share` artifact of the Web workflow's run for the same
# commit, or a Mac build's app/web/build/runtime. The same commit, as the link's tables are compiled in.
#
# The language runtime is the host module's C (sp_module_gen*.c and .h, and the wasm-rt folder): mruby and the
# runtime compiled to WebAssembly and translated to C by wasm2c. The plugin compiles that C for each architecture.
# The C is the same on every platform. If SP_MODULE_DIR is set, this script copies the host module from that
# folder: use the `host-module` artifact of the Plugin or Web workflow's run for the same commit, or a Mac build's
# app/web/build/runtime/module. Otherwise it uses app\web\build\runtime\module if a host module is already there.
# Otherwise, if Emscripten is installed, it runs app/web's scripts/build-runtime.sh --module, which builds mruby
# and wasm2c first.
#
# The engine is the engine module's C (clockwork_module_*.c and .h, and the wasm-rt and simde folders): Clockwork and
# the scsynth guest compiled to WebAssembly and translated to C by wasm2c, which SuperSonic's
# scripts/build-sandbox-module.sh builds on macOS or Linux. The plugin compiles that C for each architecture, and
# the C is the same on every platform. This script does not build it. If SP_ENGINE_MODULE_DIR is set, the engine
# module is the folder it names: use the `engine-module` artifact of the Plugin workflow's run for the same commit,
# or a Mac build's app/plugin/target/engine-module/sandbox. Otherwise it is app\plugin\target\engine-module\sandbox.
[CmdletBinding()]
param(
    [ValidateSet('x64', 'arm64')] [string[]] $Arch = @('x64', 'arm64'),
    [switch] $Test,
    [switch] $NoticeCheck,
    [string] $Sign,
    [switch] $AzureSign,
    [switch] $Zip,
    [switch] $Installer,
    [switch] $Install
)
$ErrorActionPreference = 'Stop'
Set-StrictMode -Version 3

$Here = Split-Path -Parent $PSScriptRoot                     # app\plugin
$App = Split-Path -Parent $Here                              # app
$Web = if ($env:SONIC_PI_WEB_ROOT) { $env:SONIC_PI_WEB_ROOT } else { Join-Path $App 'web' }
$Etc = if ($env:SONIC_PI_ETC) { $env:SONIC_PI_ETC } else { Join-Path (Split-Path -Parent $App) 'etc' }
$SuperSonic = Join-Path $App 'external\supersonic'
$Page = Join-Path $Web 'build\plugin-web'
$Name = 'Sonic Pi'
# VST3's interface headers, at the tag scripts/build.sh fetches (the first under the MIT licence)
$Vst3Tag = 'v3.8.1_build_84'
$Vst3 = if ($env:VST3_PLUGINTERFACES_INCLUDE_DIR) { $env:VST3_PLUGINTERFACES_INCLUDE_DIR } else { Join-Path $Here 'target\vst3_pluginterfaces' }

$Targets = @{
    x64   = @{ Triple = 'x86_64-pc-windows-msvc';  Folder = 'x86_64-win'; Vs = 'x64' }
    arm64 = @{ Triple = 'aarch64-pc-windows-msvc'; Folder = 'arm64-win';  Vs = 'arm64' }
}

function Step([string] $text) { Write-Host "==> $text" -ForegroundColor Cyan }
function Die([string] $text) { Write-Host "error: $text" -ForegroundColor Red; exit 1 }

# A native command, stopping the build when it fails.
function Run([string] $what, [scriptblock] $command) {
    & $command
    if ($LASTEXITCODE -ne 0) { Die "$what failed (exit $LASTEXITCODE)" }
}

function Find-Tool([string] $name, [string[]] $also = @()) {
    $found = Get-Command $name -ErrorAction SilentlyContinue | Select-Object -First 1
    if ($found) { return $found.Source }
    foreach ($candidate in $also) {
        $hit = Get-ChildItem $candidate -ErrorAction SilentlyContinue | Sort-Object FullName -Descending | Select-Object -First 1
        if ($hit) { return $hit.FullName }
    }
    return $null
}

# ── Tools ───────────────────────────────────────────────────────────────────
$Node = Find-Tool 'node.exe' @("$env:LOCALAPPDATA\Programs\node\*\node.exe")
if (-not $Node) { Die 'no node.exe: install Node 22' }
$env:PATH = "$(Split-Path -Parent $Node);$env:PATH"
$Bash = Find-Tool 'git.exe' | ForEach-Object { Join-Path (Split-Path -Parent (Split-Path -Parent $_)) 'bin\bash.exe' }
if (-not $Bash -or -not (Test-Path $Bash)) { $Bash = "$env:ProgramFiles\Git\bin\bash.exe" }
if (-not (Test-Path $Bash)) { Die 'no Git for Windows bash: the web runtime is built by its shell script' }
foreach ($tool in 'cargo', 'rustup', 'cmake', 'ninja', 'ruby', 'rake') {
    if (-not (Get-Command $tool -ErrorAction SilentlyContinue)) { Die "no $tool on PATH" }
}
$VsWhere = "${env:ProgramFiles(x86)}\Microsoft Visual Studio\Installer\vswhere.exe"
if (-not (Test-Path $VsWhere)) { Die 'no vswhere: install Visual Studio with the C++ tools' }
$VsPath = & $VsWhere -latest -prerelease -products * -requires Microsoft.VisualStudio.Component.VC.Tools.x86.x64 -property installationPath | Select-Object -First 1
if (-not $VsPath) { Die 'no Visual Studio with the C++ tools' }
$VcVars = Join-Path $VsPath 'VC\Auxiliary\Build\vcvarsall.bat'
# The machine's architecture, not this PowerShell's, from the machine's own PROCESSOR_ARCHITECTURE (the registry's).
# On Arm64 Windows an x64 PowerShell (Git Bash starts one) is told it is on an x64 machine: its own
# PROCESSOR_ARCHITECTURE is AMD64, and .NET's OSArchitecture is X64 there too. Going by those, the script took the
# machine for x64 and ran no arm64 test.
$HostArch = if ([Environment]::GetEnvironmentVariable('PROCESSOR_ARCHITECTURE', 'Machine') -eq 'ARM64') { 'arm64' } else { 'x64' }

$Version = (Select-String -Path (Join-Path $Here 'Cargo.toml') -Pattern '^version = "(.*)"$' | Select-Object -First 1).Matches[0].Groups[1].Value
if (-not $Version) { Die "no version in $Here\Cargo.toml" }

# A signing certificate is looked up before the build, so a missing one stops the script before the compiling.
$SignTool = $null
if ($Sign) {
    $cert = Get-ChildItem Cert:\CurrentUser\My, Cert:\LocalMachine\My -CodeSigningCert | Where-Object Thumbprint -eq $Sign | Select-Object -First 1
    if (-not $cert) { Die "no code-signing certificate with thumbprint $Sign" }
    if ($cert.NotAfter -lt (Get-Date)) { Die "the certificate $Sign expired on $($cert.NotAfter)" }
    # The x64 signtool, on Arm64 Windows too: a certificate whose key is on a card or in the cloud (Certum's
    # SimplySign) is reached through its vendor's x64 library, which the arm64 signtool cannot load, and so
    # finds no certificate ("No certificates were found that met all the given criteria").
    $SignTool = Find-Tool 'signtool.exe' @("${env:ProgramFiles(x86)}\Windows Kits\10\bin\*\x64\signtool.exe")
    if (-not $SignTool) { Die 'no signtool.exe: install the Windows SDK' }
    Write-Host "signing as: $($cert.Subject)"
}
# Azure's signing likewise: its module and the account it signs with.
$SignAzure = Join-Path $PSScriptRoot 'sign-azure.ps1'
if ($AzureSign) {
    if ($Sign) { Die '-Sign and -AzureSign each sign the build: give one' }
    if (-not (Get-Module -ListAvailable ArtifactSigning)) { Die 'no ArtifactSigning module: Install-Module ArtifactSigning' }
    foreach ($v in 'ARTIFACT_SIGNING_ENDPOINT', 'ARTIFACT_SIGNING_ACCOUNT', 'ARTIFACT_SIGNING_PROFILE') {
        if (-not [Environment]::GetEnvironmentVariable($v)) { Die "-AzureSign needs $v" }
    }
    Write-Host "signing with Azure: $env:ARTIFACT_SIGNING_ACCOUNT / $env:ARTIFACT_SIGNING_PROFILE"
}
# Inno Setup's compiler likewise, before the build.
$Iscc = $null
if ($Installer) {
    $Iscc = Find-Tool 'ISCC.exe' @("$env:LOCALAPPDATA\Programs\Inno Setup 6\ISCC.exe", "${env:ProgramFiles(x86)}\Inno Setup 6\ISCC.exe",
                                   "$env:ProgramFiles\Inno Setup 6\ISCC.exe")
    if (-not $Iscc) { Die 'no ISCC.exe: install Inno Setup 6 (winget install JRSoftware.InnoSetup)' }
}
# The share link's codec likewise, which is Emscripten's to build: without it the page build leaves it out without a
# word and the Share button fails. Built below when there is an Emscripten and no folder is named to take it from
# (SP_SHARE_DIR); else it has to be there already.
$ShareFiles = 'sp_share.mjs', 'sp_share.wasm'
$ShareDir = if ($env:SP_SHARE_DIR) { $env:SP_SHARE_DIR } else { Join-Path $Web 'build\runtime' }
$Emcc = $null
if (-not $env:SP_SHARE_DIR) {
    $Emcc = Find-Tool 'emcc.bat' @("$env:EMSDK\upstream\emscripten\emcc.bat", "$env:USERPROFILE\emsdk\upstream\emscripten\emcc.bat")
}
if (-not $Emcc) {
    $missing = @($ShareFiles | Where-Object { -not (Test-Path (Join-Path $ShareDir $_) -PathType Leaf) })
    if ($missing) {
        Die ("no $($missing -join ' or ') in $ShareDir, the share link's codec, and no Emscripten to build it with: install " +
             "Emscripten 4.0.14 (emsdk, as the head of this script says), or take both files from the 'sp_share' artifact of the " +
             "Web workflow's run for this commit, or from a Mac build's app/web/build/runtime, and put them there or in a folder SP_SHARE_DIR names")
    }
}

# Check for the host module's C before the build too. It comes from SP_MODULE_DIR when that is set, else from
# app\web\build\runtime\module if a host module is already there, else it is built below, which needs Emscripten.
$ModuleDir = Join-Path $Web 'build\runtime\module'
function Test-Module([string] $dir) { [bool](Get-ChildItem (Join-Path $dir 'sp_module_gen_*.c') -ErrorAction SilentlyContinue) -and (Test-Path (Join-Path $dir 'sp_module_gen.h') -PathType Leaf) -and (Test-Path (Join-Path $dir 'wasm-rt\wasm-rt.h') -PathType Leaf) }
if ($env:SP_MODULE_DIR) {
    if (-not (Test-Module $env:SP_MODULE_DIR)) { Die "no host module (sp_module_gen_*.c, sp_module_gen.h and wasm-rt\wasm-rt.h) in SP_MODULE_DIR ($($env:SP_MODULE_DIR))" }
} elseif (-not (Test-Module $ModuleDir) -and -not $Emcc) {
    Die ("no host module in $ModuleDir, the language runtime as C, and no Emscripten to build it with: take the 'host-module' " +
         "artifact of the Plugin or Web workflow's run for this commit, or a Mac build's app/web/build/runtime/module, and put it " +
         "there or in a folder SP_MODULE_DIR names; or install Emscripten 4.0.14 (emsdk, as the head of this script says)")
}

# The environment of Visual Studio's developer prompt for a target, for the length of $body.
function With-VsEnv([string] $target, [scriptblock] $body) {
    $spec = if ($target -eq $HostArch) { $target } else { "${HostArch}_$target" }
    $saved = @{}
    Get-ChildItem env: | ForEach-Object { $saved[$_.Name] = $_.Value }
    # On both of GitHub's Windows runners vcvarsall exited 0 and left MSVC's tools off PATH, and the build failed later
    # on a missing lib.exe. The likely cause is cmd's 8191-character line limit: vcvarsall puts its folders in front
    # of the PATH it finds, and a runner's PATH, with the toolchains set up before this script, is long. So it runs
    # with only Windows' own folders on PATH, the folders it adds go in front of the whole PATH here, and the checks
    # below stop the build with what vcvarsall said.
    $system = @("$env:SystemRoot\System32", $env:SystemRoot, "$env:SystemRoot\System32\Wbem", "$env:SystemRoot\System32\WindowsPowerShell\v1.0")
    $env:PATH = $system -join ';'
    $out = @(cmd /c "`"$VcVars`" $spec 2>&1 && echo ::vcvars-env:: && set")
    $status = $LASTEXITCODE
    $env:PATH = $saved['PATH']
    $at = -1
    for ($i = 0; $i -lt $out.Count; $i++) { if ("$($out[$i])".Trim() -eq '::vcvars-env::') { $at = $i; break } }
    $said = if ($at -gt 0) { $out[0..($at - 1)] -join "`n" } elseif ($at -lt 0) { $out -join "`n" } else { '' }
    if ($status -ne 0 -or $at -lt 0) { Die "vcvarsall $spec failed (exit $status): are the MSVC tools for $target installed? It said:`n$said" }
    $added = @()
    foreach ($line in $out[($at + 1)..($out.Count - 1)]) {
        if ("$line" -notmatch '^([^=]+)=(.*)$') { continue }
        if ($Matches[1] -eq 'PATH') { $added = @($Matches[2] -split ';' | Where-Object { $_ -and ($system -notcontains $_.TrimEnd('\')) }) }
        else { Set-Item "env:$($Matches[1])" $Matches[2] }
    }
    $env:PATH = (@($added) + $saved['PATH']) -join ';'
    # The tools the builds below run by name, each from Visual Studio's own folders: a link.exe from elsewhere (Git's
    # coreutils has one) would be a different program.
    foreach ($tool in 'cl.exe', 'lib.exe', 'link.exe') {
        $found = Get-Command $tool -CommandType Application -ErrorAction SilentlyContinue | Select-Object -First 1
        if (-not $found -or $found.Source -notlike "$VsPath\*") {
            Die "vcvarsall $spec gave no $tool of Visual Studio's (found: $(if ($found) { $found.Source } else { 'none' })). It said:`n$said"
        }
    }
    try { & $body }
    finally {
        Get-ChildItem env: | Where-Object { -not $saved.ContainsKey($_.Name) } | ForEach-Object { Remove-Item "env:$($_.Name)" }
        foreach ($k in $saved.Keys) { Set-Item "env:$k" $saved[$k] }
    }
}

function Posix([string] $path) { $path -replace '\\', '/' }

# ── SuperSonic's client ─────────────────────────────────────────────────────
# The JavaScript half of SuperSonic's scripts/build-web.sh, the part a page takes: the plugin's page runs no engine
# of its own (the plugin's is native), so its wasm, which only Emscripten builds, is not needed. A wasm stand-in is
# put in place for the page build's check that a SuperSonic build is whole, and taken away again after, so the
# client-only dist/ is never mistaken for a web build. Built from the checkout, never the CDN's: the page reads the
# engine's memory, whose layout is this checkout's.
function Build-SuperSonicClient {
    $dist = Join-Path $SuperSonic 'dist'
    $clockwork = Join-Path $SuperSonic 'clockwork'
    $esbuild = Join-Path $SuperSonic 'node_modules\.bin\esbuild.cmd'
    if (-not (Test-Path $esbuild)) { Die "no esbuild in $SuperSonic\node_modules: run npm ci there" }
    if (-not (Test-Path (Join-Path $clockwork 'dist\midi'))) {
        Step "clockwork's browser subsystems"
        # Out-Host: whatever a function doesn't send elsewhere is part of what it returns, and the script's output
        # would join $dist in the value SUPERSONIC_DIST is set to
        Run 'build-web-subsystems.sh' { & $Bash -lc "cd '$(Posix $clockwork)' && scripts/build-web-subsystems.sh" | Out-Host }
    }
    Step "SuperSonic's client, from $SuperSonic"
    $js = Join-Path $clockwork 'js'
    $env:NODE_PATH = Join-Path $SuperSonic 'node_modules'
    $release = @('--define:__DEV__=false', '--minify')
    New-Item -ItemType Directory -Force $dist | Out-Null
    Remove-Item -Recurse -Force (Join-Path $dist 'chunks'), (Join-Path $dist 'workers') -ErrorAction SilentlyContinue
    Run 'esbuild (client)' { & $esbuild (Join-Path $SuperSonic 'js\supersonic.js') --bundle --format=esm --splitting @release `
        "--outdir=$dist" '--chunk-names=chunks/[name]-[hash]' '--external:./clockwork-scsynth.wasm' --log-level=warning }
    Remove-Item (Join-Path $dist 'clockwork.js') -ErrorAction SilentlyContinue
    foreach ($entry in 'osc_channel.js', 'lib\osc_fast.js', 'lib\osc_in_pump.js', 'lib\midi_event.js', 'lib\metrics_component.js') {
        Run "esbuild ($entry)" { & $esbuild (Join-Path $js $entry) --bundle --format=esm @release "--outfile=$(Join-Path $dist (Split-Path -Leaf $entry))" --log-level=warning }
    }
    Copy-Item (Join-Path $js 'lib\metrics-*.css') $dist -ErrorAction SilentlyContinue
    New-Item -ItemType Directory -Force (Join-Path $dist 'workers'), (Join-Path $dist 'wasm') | Out-Null
    foreach ($worker in Get-ChildItem (Join-Path $js 'workers\*.js')) {
        Run "esbuild ($($worker.Name))" { & $esbuild $worker.FullName --bundle --format=iife @release "--outfile=$(Join-Path $dist "workers\$($worker.Name)")" --log-level=warning }
    }
    foreach ($sub in 'midi', 'gamepad') {
        $from = Join-Path $clockwork "dist\$sub"
        Remove-Item -Recurse -Force (Join-Path $dist $sub) -ErrorAction SilentlyContinue
        Copy-Item -Recurse $from (Join-Path $dist $sub)
        Copy-Item (Join-Path $from "clockwork_${sub}_bg.wasm") (Join-Path $dist 'wasm')
    }
    return $dist
}

# ── The share link's codec ──────────────────────────────────────────────────
# From app\sharelink, by the web's own script, every time: a codec left from an earlier build is another commit's.
# emcc is run by Git's bash, as a shell script that wants a Python: emsdk's own, and emsdk's settings, unless the
# environment has them already (emsdk_env).
if ($Emcc) {
    Step "the share link's codec, with $Emcc"
    $emscripten = Split-Path -Parent $Emcc
    $emsdk = Split-Path -Parent (Split-Path -Parent $emscripten)
    $savedPath = $env:PATH
    $ours = @()   # the variables set here, taken away again after
    $env:PATH = "$emscripten;$env:PATH"
    if (-not $env:EM_CONFIG -and (Test-Path (Join-Path $emsdk '.emscripten'))) { $env:EM_CONFIG = Join-Path $emsdk '.emscripten'; $ours += 'EM_CONFIG' }
    $python = Get-ChildItem (Join-Path $emsdk 'python\*\python.exe') -ErrorAction SilentlyContinue | Sort-Object FullName -Descending | Select-Object -First 1
    if (-not $env:EMSDK_PYTHON -and $python) { $env:EMSDK_PYTHON = $python.FullName; $ours += 'EMSDK_PYTHON' }
    try {
        Run 'build-runtime.sh --share' { & $Bash -lc "cd '$(Posix $Web)' && scripts/build-runtime.sh --share" | Out-Null }
        # Build the host module if SP_MODULE_DIR is unset and $ModuleDir has none. build-runtime.sh --module builds
        # mruby for this machine (its mrbc compiles the runtime's Ruby) and for WebAssembly, then wasm2c, then the
        # module's C. LD and AR are set to the full paths of MSVC's link.exe and lib.exe, because Git's bash puts
        # the coreutils link.exe ahead of MSVC's on PATH. The paths are quoted because mruby's build runs its tools
        # through a shell without quoting them.
        if (-not $env:SP_MODULE_DIR -and -not (Test-Module $ModuleDir)) {
            Step 'the host module, with mruby and wasm2c'
            With-VsEnv $HostArch {
                $env:LD = '"' + (Get-Command link.exe).Source + '"'
                $env:AR = '"' + (Get-Command lib.exe).Source + '"'
                try {
                    Run 'build-runtime.sh --module' { & $Bash -lc "cd '$(Posix $Web)' && scripts/build-runtime.sh --module" }
                } finally {
                    Remove-Item env:LD, env:AR
                }
            }
        }
    } finally {
        $env:PATH = $savedPath
        foreach ($variable in $ours) { Remove-Item "env:$variable" }
    }
    $missing = @($ShareFiles | Where-Object { -not (Test-Path (Join-Path $ShareDir $_) -PathType Leaf) })
    if ($missing) { Die "build-runtime.sh --share left no $($missing -join ' or ') in $ShareDir" }
}
# Copy the host module from SP_MODULE_DIR to $ModuleDir, where the plugin's build.rs reads it, unless SP_MODULE_DIR
# is that folder, with or without a \ at its end: copying would remove it first. $ModuleDir isn't there yet in a
# fresh checkout.
$SameFolder = { param($a, $b) (Resolve-Path $a).Path.TrimEnd('\', '/') -eq (Resolve-Path $b).Path.TrimEnd('\', '/') }
if ($env:SP_MODULE_DIR -and -not ((Test-Path $ModuleDir) -and (& $SameFolder $env:SP_MODULE_DIR $ModuleDir))) {
    Step "the host module, from $($env:SP_MODULE_DIR)"
    if (Test-Path $ModuleDir) { Remove-Item -Recurse -Force $ModuleDir }
    New-Item -ItemType Directory -Force $ModuleDir | Out-Null
    Copy-Item (Join-Path $env:SP_MODULE_DIR 'sp_module_gen*') $ModuleDir
    Copy-Item -Recurse (Join-Path $env:SP_MODULE_DIR 'wasm-rt') $ModuleDir
}
if (-not (Test-Module $ModuleDir)) { Die "no host module in $ModuleDir (sp_module_gen_*.c, sp_module_gen.h and wasm-rt\wasm-rt.h)" }

# ── The page ────────────────────────────────────────────────────────────────
Step 'the tutorial'
Push-Location (Join-Path $App 'server\ruby')
try {
    Run 'qt-doc.rb' { ruby bin/qt-doc.rb | Out-Null }
    Run 'web-tutorial.rb' { ruby bin/web-tutorial.rb | Out-Null }
} finally { Pop-Location }
Push-Location $Web
try {
    if (-not (Test-Path 'node_modules')) { Run 'npm ci' { npm ci --no-audit --no-fund } }
    $standIn = $null
    $ownDist = -not $env:SUPERSONIC_DIST
    if ($ownDist) {
        $ssDist = Build-SuperSonicClient
        $engineWasm = Join-Path $ssDist 'wasm\clockwork-scsynth.wasm'
        if (-not (Test-Path $engineWasm)) { $standIn = $engineWasm; Set-Content -Path $standIn -Value '' -NoNewline }
        $env:SUPERSONIC_DIST = $ssDist
    }
    try {
        Step 'the page (build-web.mjs builds the app first)'
        # the page as the plugin carries it, as scripts/build.sh builds it: the app, the examples and the tutorial. The
        # website's own pages (the plugin's sales page, its terms, Learn, Support) are the site's and are left out
        Run 'build-web.mjs' { & $Node scripts/build-web.mjs --out build/plugin-web --supersonic local --target plugin | Out-Null }
    } finally {
        if ($standIn) { Remove-Item $standIn }
        if ($ownDist) { Remove-Item env:SUPERSONIC_DIST, env:NODE_PATH -ErrorAction SilentlyContinue }
    }
} finally { Pop-Location }
if (-not (Test-Path (Join-Path $Page 'code.html'))) { Die "no built page at $Page" }
foreach ($theirs in 'plugin.html', 'plugin-terms.html') {
    if (Test-Path (Join-Path $Page $theirs)) { Die "the plugin's page has $theirs, which is the website's" }
}
if (-not (Test-Path (Join-Path $Etc 'synthdefs\compiled'))) { Die "no Sonic Pi etc\ at $Etc (set SONIC_PI_ETC)" }

if (-not (Test-Path (Join-Path $Vst3 'pluginterfaces\base\funknown.h'))) {
    Step "VST3's interface headers ($Vst3Tag)"
    New-Item -ItemType Directory -Force $Vst3 | Out-Null
    Run 'git clone' { git -c advice.detachedHead=false clone --quiet --depth 1 --branch $Vst3Tag https://github.com/steinbergmedia/vst3_pluginterfaces.git (Join-Path $Vst3 'pluginterfaces') }
}

# ── The engine module ───────────────────────────────────────────────────────
# clockwork-sys compiles the engine module's C when CLOCKWORK_SYS_CMAKE_ARGS sets -DCLOCKWORK_SANDBOX_DIR, and
# build.rs stops the build without it. Set CLOCKWORK_SYS_CMAKE_ARGS to the options in .cargo\config.toml plus that
# one, as scripts/engine-module.sh does on macOS.
$EngineModule = if ($env:SP_ENGINE_MODULE_DIR) { $env:SP_ENGINE_MODULE_DIR } else { Join-Path $Here 'target\engine-module\sandbox' }
if (-not (Test-Path (Join-Path $EngineModule 'clockwork_module.h') -PathType Leaf)) {
    Die "no engine module in $EngineModule (no clockwork_module.h): set SP_ENGINE_MODULE_DIR to the engine-module artifact of the Plugin workflow's run for this commit, or to a Mac build's app/plugin/target/engine-module/sandbox"
}
$EngineModule = Posix (Resolve-Path $EngineModule).Path
# clockwork-sys splits CLOCKWORK_SYS_CMAKE_ARGS at spaces, so a path with a space in it cannot be passed.
if ($EngineModule -match '\s') { Die "the engine module's path has a space in it: $EngineModule" }
$cargoConfig = Get-Content -Raw (Join-Path $Here '.cargo\config.toml')
if ($cargoConfig -notmatch '(?m)^CLOCKWORK_SYS_CMAKE_ARGS = "(.*)"\r?$') { Die 'no CLOCKWORK_SYS_CMAKE_ARGS in .cargo\config.toml' }
$env:CLOCKWORK_SYS_CMAKE_ARGS = "$($Matches[1]) -DCLOCKWORK_SANDBOX_DIR=$EngineModule"

# ── The plugin, for each architecture ───────────────────────────────────────
$Binaries = @{}
foreach ($a in $Arch) {
    $t = $Targets[$a]
    With-VsEnv $t.Vs {
        Step "the plugin for $a ($($t.Triple))"
        Run "rustup target add $($t.Triple)" { rustup target add $t.Triple | Out-Null }
        # Ninja, not the Visual Studio generator: build.rs reads Clockwork's flags from compile_commands.json,
        # which only a Makefile or Ninja generator writes. vcvarsall has chosen the compiler for this target.
        $env:CMAKE_GENERATOR = 'Ninja'
        $env:VST3_PLUGINTERFACES_INCLUDE_DIR = $Vst3
        Push-Location $Here
        # Save cargo's JSON messages as cargo-build.jsonl in the build's folder. scripts\sbom.mjs reads the OUT_DIR
        # of the plugin's build script from them, to find compile_commands.json and the engine's CMake build, and
        # checks the SBOM's component lists against both. cargo still prints compiler diagnostics to the terminal.
        $messages = Join-Path $Here "target\$($t.Triple)\release\cargo-build.jsonl"
        New-Item -ItemType Directory -Force (Split-Path -Parent $messages) | Out-Null
        try {
            Run 'cargo build' { cargo build --release --target $t.Triple --message-format=json-render-diagnostics | Set-Content -Encoding utf8 $messages }
            # Run the tests in the build's environment, so cargo reuses what it built (the engine, the host module) and
            # only builds the tests. The offline tests count time in rendered frames, so a slow machine gives the same
            # results. The live tests (test/sound.rs) render in real time, so we run them on a developer's machine.
            if ($Test -and ($a -eq $HostArch -or $HostArch -eq 'arm64')) {
                Step "the library's tests and the offline tests for $a"
                Run 'cargo test' { cargo test --release --target $t.Triple --lib --test offline }
            }
        } finally { Pop-Location }
    }
    $Binaries[$a] = Join-Path $Here "target\$($t.Triple)\release\sonic_pi_plugin.dll"
}

# ── The bundle ──────────────────────────────────────────────────────────────
Step 'the bundle'
$Bundle = Join-Path $Here "dist\$Name.vst3"
if (Test-Path $Bundle) { Remove-Item -Recurse -Force $Bundle }
$Resources = Join-Path $Bundle 'Contents\Resources'
foreach ($a in $Arch) {
    $dir = Join-Path $Bundle "Contents\$($Targets[$a].Folder)"
    New-Item -ItemType Directory -Force $dir | Out-Null
    Copy-Item $Binaries[$a] (Join-Path $dir "$Name.vst3")
}
# The page, less what only the web's own engine and runtime use, as scripts/build.sh leaves out: in the plugin the
# sound is the plugin's and so is the runtime (web/runtime.js inPlugin). Also remove the client's MIDI and game
# controller modules (engine\midi, engine\gamepad and their wasm files): the client only loads them when it is
# created with the midi or gamepad option, and bootPluginEngine (web/sonic_pi.js) sets neither. Keep the other wasm
# file beside the runtime, sp_share: the Share button makes its links with it.
Copy-Item -Recurse $Page (Join-Path $Resources 'page')
$p = Join-Path $Resources 'page'
Get-ChildItem $p -Recurse -Filter *.map | Remove-Item
foreach ($gone in 'engine\samples', 'engine\synthdefs', 'engine\wasm\clockwork-scsynth*', 'engine\midi', 'engine\gamepad',
                  'engine\wasm\clockwork_midi_bg.wasm', 'engine\wasm\clockwork_gamepad_bg.wasm', 'runtime\sp_runtime.wasm', 'buffers') {
    Remove-Item -Recurse -Force (Join-Path $p $gone) -ErrorAction SilentlyContinue
}
# The codec, from where it was built or found above: the page build brings it only when the wasm runtime is built
# too (lib/runtime-assets.mjs copyRuntime), which it is not here.
New-Item -ItemType Directory -Force (Join-Path $p 'runtime') | Out-Null
foreach ($f in $ShareFiles) { Copy-Item -Force (Join-Path $ShareDir $f) (Join-Path $p 'runtime') }
New-Item -ItemType Directory -Force (Join-Path $Resources 'synthdefs') | Out-Null
Copy-Item (Join-Path $Etc 'synthdefs\compiled\*.scsyndef') (Join-Path $Resources 'synthdefs')
# Only the sounds the plugin loads: etc\samples and etc\buffers also hold the repository's README.md and the script
# that made the noise tables (generate_noise.py), which a bundle has no use for.
New-Item -ItemType Directory -Force (Join-Path $Resources 'samples'), (Join-Path $Resources 'buffers') | Out-Null
Copy-Item (Join-Path $Etc 'samples\*.flac') (Join-Path $Resources 'samples')
Copy-Item (Join-Path $Etc 'buffers\*.wav') (Join-Path $Resources 'buffers')

if ($Sign) {
    Step 'sign'
    foreach ($a in $Arch) {
        $binary = Join-Path $Bundle "Contents\$($Targets[$a].Folder)\$Name.vst3"
        Run "signtool sign ($a)" { & $SignTool sign /sha1 $Sign /fd sha256 /tr http://time.certum.pl /td sha256 /d 'Sonic Pi' $binary }
        Run "signtool verify ($a)" { & $SignTool verify /pa /q $binary }
    }
}
if ($AzureSign) {
    Step 'sign (Azure)'
    $binaries = @($Arch | ForEach-Object { Join-Path $Bundle "Contents\$($Targets[$_].Folder)\$Name.vst3" })
    Run 'sign-azure.ps1' { & pwsh -NoProfile -File $SignAzure -Description 'Sonic Pi' @binaries }
}

$size = { param($dir) '{0:N0} MB' -f ((Get-ChildItem $dir -Recurse -File | Measure-Object Length -Sum).Sum / 1MB) }
Write-Host "built $Bundle ($($Arch -join ', ')): page $(& $size $p), samples $(& $size (Join-Path $Resources 'samples'))"

if ($NoticeCheck) {
    foreach ($a in $Arch) {
        if (-not ($a -eq $HostArch -or $HostArch -eq 'arm64')) {
            Write-Host "the editor's notice was not checked for $($a): this machine is $HostArch, which can't run $a code"
            continue
        }
        Step "the editor's notice, in the test host for $a"
        $hostExe = Join-Path $Here "target\host_win-$a.exe"
        # Under target, not the temporary folder: the notice names the bundle's folder as Windows gives it to the
        # plugin, and a runner's temporary folder can be spelt in its short form (RUNNER~1), which wouldn't match.
        $work = Join-Path $Here "target\notice-check-$a"
        if (Test-Path $work) { Remove-Item -Recurse -Force $work }
        New-Item -ItemType Directory -Force $work | Out-Null
        # With-VsEnv puts the environment back afterwards, the variables set for the test host with it
        With-VsEnv $Targets[$a].Vs {
            try {
                Run 'cl host_win.cpp' { cl /nologo /std:c++17 /EHsc /O2 /W3 "/I$Vst3" "/Fe$hostExe" "/Fo$(Join-Path $work 'host_win.obj')" (Join-Path $Here 'test\host_win.cpp') ole32.lib user32.lib | Out-Host }
                # No WebView2 to be found: an empty folder where the plugin is told to look for it
                $noWebView2 = Join-Path $work 'no-webview2'
                New-Item -ItemType Directory -Force $noWebView2 | Out-Null
                $env:WEBVIEW2_BROWSER_EXECUTABLE_FOLDER = $noWebView2
                $env:SONIC_PI_PLUGIN_LOG = Join-Path $work 'no-webview2.log'
                Run "the notice with no WebView2 ($a)" { & $hostExe $Bundle 5 nopage "Microsoft Edge WebView2 isn't installed." | Out-Host }
                Remove-Item env:WEBVIEW2_BROWSER_EXECUTABLE_FOLDER
                # No page: a copy of the bundle without its page folder
                $copy = Join-Path $work "$Name.vst3"
                Copy-Item -Recurse $Bundle $copy
                Remove-Item -Recurse -Force (Join-Path $copy 'Contents\Resources\page')
                $env:SONIC_PI_PLUGIN_LOG = Join-Path $work 'no-page.log'
                Run "the notice with no page ($a)" { & $hostExe $copy 5 nopage "The interface's files are missing from $copy." | Out-Host }
            } finally {
                # The x64 host on Arm64 Windows leaves the copy's binary locked for a moment after it exits.
                foreach ($try in 1..20) {
                    Remove-Item -Recurse -Force $work -ErrorAction SilentlyContinue
                    if (-not (Test-Path $work)) { break }
                    Start-Sleep -Milliseconds 250
                }
                if (Test-Path $work) { Write-Host "left behind, still in use: $work" }
            }
        }
    }
}

if ($Zip) {
    $zipPath = Join-Path $Here "dist\Sonic-Pi-Plugin-$Version-windows.zip"
    Remove-Item $zipPath -ErrorAction SilentlyContinue
    # Windows' own bsdtar: a zip with forward slashes, which every unzip reads (Compress-Archive in Windows
    # PowerShell writes backslashes). By its full path: Git's tar is ahead of it on PATH from Git's bash, and takes
    # C: for a remote host.
    Push-Location (Join-Path $Here 'dist')
    try { Run 'tar' { & "$env:WINDIR\System32\tar.exe" -a -c -f $zipPath "$Name.vst3" } } finally { Pop-Location }
    Write-Host "zipped $zipPath ($('{0:N0} MB' -f ((Get-Item $zipPath).Length / 1MB)))"
}

if ($Installer) {
    Step 'the installer'
    $out = Join-Path $Here 'dist'
    $setup = Join-Path $out "Sonic-Pi-Plugin-$Version-windows-setup.exe"
    Remove-Item $setup -ErrorAction SilentlyContinue
    $iss = @("/DVersion=$Version", "/DBundle=$Bundle", "/DOutDir=$out", '/Q')
    if ($Sign) {
        # Inno Setup signs the installer and the uninstaller inside it with this command: $f the file, $q a quote.
        $iss += '/DSign', "/Ssigntool=`$q$SignTool`$q sign /sha1 $Sign /fd sha256 /tr http://time.certum.pl /td sha256 /d `$qSonic Pi Plugin`$q `$f"
    }
    if ($AzureSign) {
        # The same, through sign-azure.ps1, which also checks each signature it makes. Inno Setup quotes $f itself.
        $iss += '/DSign', "/Ssigntool=pwsh -NoProfile -File `$q$SignAzure`$q -Description `$qSonic Pi Plugin`$q `$f"
    }
    Run 'ISCC' { & $Iscc @iss (Join-Path $PSScriptRoot 'installer-windows.iss') }
    if ($Sign) { Run 'signtool verify (installer)' { & $SignTool verify /pa /q $setup } }
    Write-Host "installer $setup ($('{0:N0} MB' -f ((Get-Item $setup).Length / 1MB)))"
}

if ($Install) {
    $dest = Join-Path $env:CommonProgramFiles 'VST3'
    New-Item -ItemType Directory -Force $dest | Out-Null
    if (Test-Path (Join-Path $dest "$Name.vst3")) { Remove-Item -Recurse -Force (Join-Path $dest "$Name.vst3") }
    Copy-Item -Recurse $Bundle $dest
    Write-Host "installed $dest\$Name.vst3"
}
