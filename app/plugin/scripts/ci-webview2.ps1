# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (c) 2026 Sam Aaron
#
# Installs WebView2 on a CI runner if it's missing (.github/workflows/plugin.yml). The plugin's editor needs it on
# Windows. Windows 11 includes it; otherwise this runs Microsoft's Evergreen installer. The registry key and the
# installer URL are the ones Microsoft documents.

$ErrorActionPreference = 'Stop'
$key = 'HKLM:\SOFTWARE\WOW6432Node\Microsoft\EdgeUpdate\Clients\{F3017226-FE2A-4295-8BDF-00C3A9A7E4C5}'
$have = (Get-ItemProperty $key -ErrorAction SilentlyContinue).pv
if ($have -and $have -ne '0.0.0.0') { Write-Host "WebView2 $have"; exit 0 }
Invoke-WebRequest 'https://go.microsoft.com/fwlink/p/?LinkId=2124703' -OutFile "$env:RUNNER_TEMP\webview2-setup.exe"
Start-Process -Wait "$env:RUNNER_TEMP\webview2-setup.exe" -ArgumentList '/silent', '/install'
$have = (Get-ItemProperty $key -ErrorAction SilentlyContinue).pv
if (-not $have -or $have -eq '0.0.0.0') { Write-Host 'no WebView2 after installing it'; exit 1 }
Write-Host "WebView2 $have, installed"
