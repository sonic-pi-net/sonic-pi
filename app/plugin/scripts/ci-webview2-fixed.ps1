# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (c) 2026 Sam Aaron
#
# Gets Microsoft's Fixed Version WebView2 runtime 156 for this runner's architecture, for a second run of the lockdown's
# tests/outbound.rs (.github/workflows/plugin.yml). The plugin runs in whatever WebView2 the user's machine has, which
# can be older than the runner's, so the lockdown has to hold in an older one too.
#
# The cab goes in $env:RUNNER_TEMP\webview2-fixed\cab, which the workflow caches: Microsoft's download page lists only
# the five newest versions. A cab already there is used if its SHA-256 matches; otherwise it's downloaded and must
# match. It's expanded into $env:RUNNER_TEMP\webview2-fixed\runtime. Two lines go to $env:GITHUB_OUTPUT: `folder`, the
# folder for WEBVIEW2_BROWSER_EXECUTABLE_FOLDER (the one that holds msedgewebview2.exe), and `major`, the runtime's
# major version, for LOCKDOWN_WEBVIEW2_MAJOR.

$ErrorActionPreference = 'Stop'
$version = '156.0.4314.58'
$files = 'https://msedge.sf.dl.delivery.mp.microsoft.com/filestreamingservice/files'
$cabs = @{
    'X64'   = @{
        url    = "$files/b7919cc9-680d-4253-bf32-732988e68aa6/Microsoft.WebView2.FixedVersionRuntime.$version.x64.cab"
        sha256 = '857dcfd6f7035508a29645fa2978c3a6a841f220df77cc366d318894e19f4792'
    }
    'ARM64' = @{
        url    = "$files/430af98a-f807-40f7-b2a4-a056341c1618/Microsoft.WebView2.FixedVersionRuntime.$version.arm64.cab"
        sha256 = '43311fb4c48d9e7a5ce5a9664dacfc2055348d42e275b30e72c04cc00303ff88'
    }
}
$cab = $cabs[$env:RUNNER_ARCH]
if (-not $cab) { Write-Host "no Fixed Version WebView2 here for $env:RUNNER_ARCH"; exit 1 }

$root = Join-Path $env:RUNNER_TEMP 'webview2-fixed'
$file = Join-Path $root "cab\$version-$($env:RUNNER_ARCH).cab"
New-Item -ItemType Directory -Force (Split-Path $file) | Out-Null
$sha256 = { (Get-FileHash -Algorithm SHA256 $file).Hash.ToLowerInvariant() }
if ((Test-Path $file) -and (& $sha256) -eq $cab.sha256) {
    Write-Host "the cached cab"
} else {
    Invoke-WebRequest $cab.url -OutFile $file
    $got = & $sha256
    if ($got -ne $cab.sha256) { Write-Host "the downloaded cab's SHA-256 is $got, not $($cab.sha256)"; exit 1 }
}

# The cab holds one folder, named after itself, with msedgewebview2.exe in it.
$runtime = Join-Path $root 'runtime'
Remove-Item -Recurse -Force $runtime -ErrorAction SilentlyContinue
New-Item -ItemType Directory -Force $runtime | Out-Null
expand.exe $file -F:* $runtime | Out-Null
if ($LASTEXITCODE -ne 0) { Write-Host "expand.exe failed with $LASTEXITCODE"; exit 1 }
$folder = Get-ChildItem $runtime -Directory | Where-Object { Test-Path (Join-Path $_.FullName 'msedgewebview2.exe') } | Select-Object -First 1
if (-not $folder) { Write-Host "no msedgewebview2.exe in the expanded cab"; exit 1 }

"folder=$($folder.FullName)" >> $env:GITHUB_OUTPUT
"major=$($version.Split('.')[0])" >> $env:GITHUB_OUTPUT
Write-Host "WebView2 $version in $($folder.FullName)"
