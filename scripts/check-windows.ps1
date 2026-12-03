# Unpacks a zip from build-windows.ps1 and runs the binary in it: it must start,
# must not need the Visual C++ runtime, must find the self-update command, must
# check, format and explain ABL files by Windows paths, and must expose the
# native Windows commands (build, run, daemon, lsp, mcp, debug-adapter,
# dotnet-catalog).
#
#   pwsh -NoProfile -File scripts/check-windows.ps1 dist/oxabl-x86_64-pc-windows-msvc.zip
param([Parameter(Mandatory = $true)][string]$Zip)

$ErrorActionPreference = 'Stop'
$Zip = (Resolve-Path -LiteralPath $Zip).ProviderPath
$work = Join-Path ([System.IO.Path]::GetTempPath()) ('oxabl-check-' + [guid]::NewGuid().ToString('N'))
New-Item -ItemType Directory -Force -Path $work | Out-Null

function Fail([string]$Message) { throw $Message }

# Runs oxabl with $Arguments and returns the exit code, output and error text.
function Invoke-Oxabl([string[]]$Arguments) {
    $info = New-Object System.Diagnostics.ProcessStartInfo
    $info.FileName = $script:exe
    $info.Arguments = ($Arguments | ForEach-Object { '"' + $_ + '"' }) -join ' '
    $info.UseShellExecute = $false
    $info.RedirectStandardOutput = $true
    $info.RedirectStandardError = $true
    $info.RedirectStandardInput = $true
    $info.CreateNoWindow = $true
    # No update check, and no network, in a check of the package.
    $info.EnvironmentVariables['OXABL_NO_SELF_UPDATE'] = '1'
    $process = [System.Diagnostics.Process]::Start($info)
    $process.StandardInput.Close()
    $out = $process.StandardOutput.ReadToEndAsync()
    $err = $process.StandardError.ReadToEndAsync()
    if (-not $process.WaitForExit(120000)) { $process.Kill(); Fail "oxabl $Arguments did not end in 120 s" }
    return @{ Code = $process.ExitCode; Out = $out.Result; Err = $err.Result }
}

function Expect([string]$What, $Run, [int]$Code) {
    if ($Run.Code -ne $Code) {
        Fail "${What}: exit code $($Run.Code), wanted $Code`n$($Run.Out)`n$($Run.Err)"
    }
}

try {
    Expand-Archive -LiteralPath $Zip -DestinationPath (Join-Path $work 'unpacked')
    $script:exe = Join-Path $work 'unpacked\oxabl.exe'
    if (-not (Test-Path -LiteralPath $script:exe)) { Fail 'the archive holds no oxabl.exe at its top level' }

    $version = Invoke-Oxabl @('--version')
    Expect '--version' $version 0
    if ($version.Out.Trim() -notmatch '^oxabl \d+\.\d+\.\d+$') { Fail "--version says: $($version.Out)" }

    # A binary that links the dynamic Visual C++ runtime does not start on a clean machine.
    $text = [System.Text.Encoding]::GetEncoding(28591).GetString([System.IO.File]::ReadAllBytes($script:exe))
    if ($text -match '(?i)VCRUNTIME140|MSVCP140') { Fail 'the binary needs the Visual C++ runtime' }

    $help = Invoke-Oxabl @('self-update', '--help')
    Expect 'self-update --help' $help 0
    if ($help.Out -notmatch '--check') { Fail 'self-update --help does not name --check' }

    # Windows paths: a drive letter, backslashes, forward slashes, a space.
    $project = Join-Path $work 'a project'
    New-Item -ItemType Directory -Force -Path $project | Out-Null
    $clean = Join-Path $project 'clean.p'
    $messy = Join-Path $project 'messy.p'
    $unused = Join-Path $project 'unused.p'
    [System.IO.File]::WriteAllText($clean, "MESSAGE `"hi`".`n")
    [System.IO.File]::WriteAllText($messy, "DO:`nMESSAGE `"x`".`nEND.`n")
    [System.IO.File]::WriteAllText($unused, "DEFINE VARIABLE v-total AS INTEGER NO-UNDO.`n")

    Expect 'check of a clean file' (Invoke-Oxabl @('check', $clean)) 0
    Expect 'check by forward slashes' (Invoke-Oxabl @('check', ($clean -replace '\\', '/'))) 0
    $finding = Invoke-Oxabl @('check', $unused)
    Expect 'check of a file with a finding' $finding 1
    if ($finding.Out -notmatch 'LINT0002') { Fail "check did not report LINT0002:`n$($finding.Out)" }
    if (-not $finding.Out.Contains("$unused`:1:")) { Fail "check did not name the path as given:`n$($finding.Out)" }
    Expect 'format --check of a formatted file' (Invoke-Oxabl @('format', '--check', $clean)) 0
    Expect 'format --check of a mis-indented file' (Invoke-Oxabl @('format', '--check', $messy)) 1

    $effects = Join-Path $project 'find.p'
    [System.IO.File]::WriteAllText($effects, "FIND FIRST customer NO-LOCK NO-ERROR.`n")
    $explained = Invoke-Oxabl @('explain', $effects)
    Expect 'explain of a file with a database read' $explained 0
    if ($explained.Out -notmatch 'read \?:customer no-lock') { Fail "explain did not report the read:`n$($explained.Out)" }

    # Every command except the Unix-only remote-cache feature runs natively on Windows.
    foreach ($subcommand in @('build', 'run', 'daemon', 'lsp', 'mcp', 'debug-adapter', 'dotnet-catalog')) {
        $subHelp = Invoke-Oxabl @($subcommand, '--help')
        Expect "$subcommand --help" $subHelp 0
        if ($subHelp.Err -match 'WSL' -or $subHelp.Out -match 'needs WSL') {
            Fail "oxabl $subcommand --help still claims it needs WSL:`n$($subHelp.Out)`n$($subHelp.Err)"
        }
    }
    # MCP server starts natively and exits cleanly on immediate stdin EOF.
    Expect 'mcp EOF exit' (Invoke-Oxabl @('mcp', '--root', $project)) 0
    Write-Output "ok: $($version.Out.Trim())"
} finally {
    Remove-Item -LiteralPath $work -Recurse -Force -ErrorAction SilentlyContinue
}
