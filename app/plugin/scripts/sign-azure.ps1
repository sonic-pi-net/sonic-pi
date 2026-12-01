# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (c) 2026 Sam Aaron
#
# Signs files as Sonic Pi Ltd with Azure Artifact Signing, timestamped, and checks each signature afterwards.
#
#   scripts\sign-azure.ps1 [-Description <text>] <file>...
#
# The signing account and certificate profile come from ARTIFACT_SIGNING_ENDPOINT, ARTIFACT_SIGNING_ACCOUNT and
# ARTIFACT_SIGNING_PROFILE, which the release environment sets (.github/workflows/plugin.yml, release-windows). It
# signs as whoever is signed in to Azure, which in CI is the release app (azure/login). It needs Azure's
# ArtifactSigning PowerShell module (Install-Module ArtifactSigning) and the Windows SDK's signtool.
#
# build-windows.ps1 -AzureSign runs it for the plugin's binaries, and Inno Setup runs it for the installer and for the
# uninstaller inside it. So every failure exits non-zero, including a signature that doesn't verify afterwards.
param(
    [string] $Description = 'Sonic Pi Plugin',
    [Parameter(Mandatory, ValueFromRemainingArguments)] [string[]] $Files
)
$ErrorActionPreference = 'Stop'
Set-StrictMode -Version 3

function Fail([string] $text) { [Console]::Error.WriteLine("sign-azure: $text"); exit 1 }

foreach ($v in 'ARTIFACT_SIGNING_ENDPOINT', 'ARTIFACT_SIGNING_ACCOUNT', 'ARTIFACT_SIGNING_PROFILE') {
    if (-not [Environment]::GetEnvironmentVariable($v)) { Fail "$v is not set" }
}
# The x64 signtool, as build-windows.ps1 uses: the newest Windows SDK's.
$signTool = Get-ChildItem "${env:ProgramFiles(x86)}\Windows Kits\10\bin\*\x64\signtool.exe" -ErrorAction SilentlyContinue |
    Sort-Object FullName -Descending | Select-Object -First 1
if (-not $signTool) { Fail 'no signtool.exe: install the Windows SDK' }

Import-Module ArtifactSigning
$params = @{
    Endpoint               = $env:ARTIFACT_SIGNING_ENDPOINT
    CodeSigningAccountName = $env:ARTIFACT_SIGNING_ACCOUNT
    CertificateProfileName = $env:ARTIFACT_SIGNING_PROFILE
    Files                  = ($Files -join ',')
    FileDigest             = 'SHA256'
    TimestampRfc3161       = 'http://timestamp.acs.microsoft.com'
    TimestampDigest        = 'SHA256'
    Description            = $Description
}
try { Invoke-ArtifactSigning @params } catch { Fail "signing $($Files -join ', ') failed: $_" }

# signtool reads a signature by the file's contents, so it checks a .vst3 (a DLL) and Inno Setup's uninstaller
# whatever their names. The chain has to end in Sonic Pi Ltd, and the signature has to carry a timestamp, or it stops
# being valid when the certificate expires (Artifact Signing's last three days).
foreach ($f in $Files) {
    $said = & $signTool.FullName verify /pa /v $f 2>&1 | Out-String
    if ($LASTEXITCODE -ne 0) { Fail "$f does not verify:`n$said" }
    if ($said -notmatch 'Issued to: Sonic Pi Ltd') { Fail "$f is not signed by Sonic Pi Ltd:`n$said" }
    if ($said -notmatch 'The signature is timestamped') { Fail "$f has no timestamp:`n$said" }
    Write-Host "signed as Sonic Pi Ltd, timestamped: $f"
}
