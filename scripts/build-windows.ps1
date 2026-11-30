# Builds the oxabl binary for x86_64-pc-windows-msvc with self-update and packs
# it. It writes oxabl-x86_64-pc-windows-msvc.zip (holding oxabl.exe at its top
# level) and its .sha256 file into <out dir>. The remote cache is not in this
# build: its crypto crate needs a Unix system.
#
#   pwsh -NoProfile -File scripts/build-windows.ps1 dist
param([Parameter(Mandatory = $true)][string]$Out)

$ErrorActionPreference = 'Stop'
$root = Split-Path -Parent $PSScriptRoot
$name = 'oxabl-x86_64-pc-windows-msvc.zip'

Push-Location $root
try {
    cargo build --release --locked -p oxabl --features self-update
    if ($LASTEXITCODE -ne 0) { throw "cargo build failed with exit code $LASTEXITCODE" }
} finally {
    Pop-Location
}

New-Item -ItemType Directory -Force -Path $Out | Out-Null
$Out = (Resolve-Path -LiteralPath $Out).ProviderPath
$zip = Join-Path $Out $name
Remove-Item -LiteralPath $zip -Force -ErrorAction SilentlyContinue
Compress-Archive -LiteralPath (Join-Path $root 'target/release/oxabl.exe') -DestinationPath $zip

$digest = (Get-FileHash -Algorithm SHA256 -LiteralPath $zip).Hash.ToLowerInvariant()
[System.IO.File]::WriteAllText("$zip.sha256", "$digest  $name`n", (New-Object System.Text.UTF8Encoding $false))
Write-Output "$digest  $name"
