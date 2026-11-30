# Installs the oxabl binary for Windows x86_64.
#
#   irm https://raw.githubusercontent.com/oxabl-project/oxabl/master/scripts/install.ps1 | iex
#
# It puts the newest release in %LOCALAPPDATA%\oxabl\bin\oxabl.exe (or in
# $env:OXABL_INSTALL_DIR) and writes the install record
# $env:XDG_DATA_HOME\oxabl\install.json, or ~\.local\share\oxabl\install.json,
# which lets that binary update itself (`oxabl self-update`).
#
# $env:OXABL_VERSION = '5.2.0' installs that version. $env:OXABL_UPDATE_API_URL
# replaces the GitHub API for a test; it is used only for a loopback host, and
# only a run with such a URL skips the check for Windows.
#
# $env:OXABL_INSTALL_DEBUG = '1' also prints the place of an error in the script.
#
# The download is checked against the SHA-256 of the release and started once
# with --version before it replaces the old binary. Any failure leaves the old
# binary as it was. It works in Windows PowerShell 5.1 and in PowerShell 7.

$ErrorActionPreference = 'Stop'

$Repo = 'oxabl-project/oxabl'
$Asset = 'oxabl-x86_64-pc-windows-msvc.zip'
$Entry = 'oxabl.exe'
$TagPrefix = 'oxabl-v'

# The parsed host decides, never the text: `http://localhost@evil.example/` has
# the host evil.example.
function Get-UriParts([string]$Url) {
    $uri = $null
    if (-not [System.Uri]::TryCreate($Url, [System.UriKind]::Absolute, [ref]$uri)) { return $null }
    return $uri
}

function Test-Loopback([string]$Url) {
    $uri = Get-UriParts $Url
    if (-not $uri) { return $false }
    if ($uri.Scheme -ne 'http' -and $uri.Scheme -ne 'https') { return $false }
    if ($uri.UserInfo) { return $false }
    return @('127.0.0.1', 'localhost', '[::1]', '::1') -contains $uri.Host
}

# https only, as install.sh. A loopback API URL may use http, but only the
# first request: a redirect never leaves https.
function Test-Allowed([string]$Url, [bool]$First) {
    $uri = Get-UriParts $Url
    if (-not $uri) { return $false }
    if ($uri.Scheme -eq 'https') { return $true }
    return $First -and (Test-Loopback $Url)
}

# Downloads $Url to $OutFile and returns the response headers. Each redirect is
# checked, so a link to a URL that is not https stops the install.
function Get-Url([string]$Url, [string]$OutFile) {
    for ($hops = 0; $hops -le 5; $hops++) {
        if (-not (Test-Allowed $Url ($hops -eq 0))) { throw "refusing ${Url}: not https" }
        $request = [System.Net.HttpWebRequest]::Create($Url)
        $request.UserAgent = 'oxabl-install-ps1'
        $request.AllowAutoRedirect = $false
        $request.Timeout = 60000
        $request.ReadWriteTimeout = 600000
        try {
            $response = $request.GetResponse()
        } catch [System.Net.WebException] {
            $code = ''
            if ($_.Exception.Response) { $code = " ($([int]$_.Exception.Response.StatusCode))" }
            throw "cannot fetch ${Url}${code}: $($_.Exception.Message)"
        }
        try {
            $status = [int]$response.StatusCode
            if ($status -ge 300 -and $status -lt 400) {
                $location = $response.Headers['Location']
                if (-not $location) { throw "${Url} redirected with no location" }
                $Url = (New-Object System.Uri((New-Object System.Uri $Url), $location)).AbsoluteUri
                continue
            }
            if ($status -ne 200) { throw "${Url} answered $status" }
            $out = [System.IO.File]::Create($OutFile)
            try {
                $stream = $response.GetResponseStream()
                try { $stream.CopyTo($out) } finally { $stream.Dispose() }
            } finally {
                $out.Dispose()
            }
            # The comma keeps the collection from unrolling into its keys.
            return , $response.Headers
        } finally {
            $response.Close()
        }
    }
    throw 'too many redirects'
}

# The parsed document as an array: a list is its items, an object is one item.
# Windows PowerShell 5.1 emits a parsed list as one object, so the items are
# taken out one by one.
function Read-Json([string]$File) {
    $parsed = ConvertFrom-Json -InputObject ([System.IO.File]::ReadAllText($File))
    $items = New-Object System.Collections.ArrayList
    if ($parsed -is [System.Array]) {
        foreach ($item in $parsed) { [void]$items.Add($item) }
    } elseif ($null -ne $parsed) {
        [void]$items.Add($parsed)
    }
    return , $items.ToArray()
}

function Get-NextLink([string]$Link) {
    if (-not $Link) { return $null }
    foreach ($part in $Link.Split(',')) {
        if ($part -match '<([^>]*)>\s*;.*rel="next"') { return $Matches[1] }
    }
    return $null
}

# The highest plain X.Y.Z among the tags oxabl-vX.Y.Z, following the pages.
function Get-NewestVersion([string]$Api, [string]$Work) {
    $url = "$Api/repos/$Repo/git/matching-refs/tags/${TagPrefix}?per_page=100"
    $file = Join-Path $Work 'refs.json'
    $versions = @()
    $pages = 0
    while ($url) {
        $pages++
        if ($pages -gt 50) { throw 'too many pages of tags' }
        try {
            $headers = Get-Url $url $file
        } catch {
            throw "cannot read the list of releases from ${url}: $($_.Exception.Message)"
        }
        foreach ($item in (Read-Json $file)) {
            if ($item.ref -match "^refs/tags/$TagPrefix(\d+\.\d+\.\d+)$") {
                $versions += [version]$Matches[1]
            }
        }
        $url = Get-NextLink $headers['Link']
    }
    if ($versions.Count -eq 0) { throw 'no release of oxabl was found' }
    return ($versions | Sort-Object | Select-Object -Last 1).ToString()
}

function Get-FileSha256([string]$File) {
    $sha = [System.Security.Cryptography.SHA256]::Create()
    try {
        $stream = [System.IO.File]::OpenRead($File)
        try { $bytes = $sha.ComputeHash($stream) } finally { $stream.Dispose() }
    } finally {
        $sha.Dispose()
    }
    return (($bytes | ForEach-Object { $_.ToString('x2') }) -join '')
}

# Writes the entry $Entry of the zip $Zip to $Target. Only that name, at the top
# level, counts; the rest of the archive is never written.
function Expand-Entry([string]$Zip, [string]$Target) {
    Add-Type -AssemblyName System.IO.Compression.FileSystem
    $archive = [System.IO.Compression.ZipFile]::OpenRead($Zip)
    try {
        $matching = @($archive.Entries | Where-Object { $_.FullName -ceq $Entry })
        if ($matching.Count -ne 1) { throw "the zip archive holds $($matching.Count) entries named $Entry" }
        [System.IO.Compression.ZipFileExtensions]::ExtractToFile($matching[0], $Target, $false)
    } finally {
        $archive.Dispose()
    }
}

# Runs `$Binary --version` for at most 15 s and returns its first line.
function Get-VersionLine([string]$Binary) {
    $info = New-Object System.Diagnostics.ProcessStartInfo
    $info.FileName = $Binary
    $info.Arguments = '--version'
    $info.UseShellExecute = $false
    $info.RedirectStandardOutput = $true
    $info.RedirectStandardError = $true
    $info.CreateNoWindow = $true
    $process = [System.Diagnostics.Process]::Start($info)
    try {
        $reading = $process.StandardOutput.ReadToEndAsync()
        $process.StandardError.ReadToEndAsync() | Out-Null
        if (-not $process.WaitForExit(15000)) {
            $process.Kill()
            throw 'the downloaded binary did not answer --version in 15 s'
        }
        if ($process.ExitCode -ne 0) { throw 'the downloaded binary failed on --version' }
        return $reading.Result.Trim()
    } finally {
        $process.Dispose()
    }
}

function Remove-Quietly([string]$Path) {
    if ($Path) { Remove-Item -LiteralPath $Path -Recurse -Force -ErrorAction SilentlyContinue }
}

function Install-Oxabl {
    [Net.ServicePointManager]::SecurityProtocol = [Net.ServicePointManager]::SecurityProtocol -bor [Net.SecurityProtocolType]::Tls12

    $api = 'https://api.github.com'
    $loopbackApi = $false
    if ($env:OXABL_UPDATE_API_URL) {
        if (Test-Loopback $env:OXABL_UPDATE_API_URL) {
            $api = $env:OXABL_UPDATE_API_URL.TrimEnd('/')
            $loopbackApi = $true
        } else {
            [Console]::Error.WriteLine('warning: OXABL_UPDATE_API_URL is not a loopback URL; ignored')
        }
    }

    if (-not $loopbackApi) {
        $onWindows = ($PSVersionTable.PSEdition -eq 'Desktop') -or ($IsWindows -eq $true)
        if (-not $onWindows) {
            throw 'this installer is for Windows. On Linux, use scripts/install.sh. On macOS, use `cargo install oxabl`.'
        }
        $arch = $env:PROCESSOR_ARCHITEW6432
        if (-not $arch) { $arch = $env:PROCESSOR_ARCHITECTURE }
        if ($arch -ne 'AMD64' -and $arch -ne 'ARM64') {
            throw "unsupported architecture ${arch}: the release has a Windows x86_64 binary only. Use ``cargo install oxabl``."
        }
    }

    if ($env:OXABL_INSTALL_DIR) {
        $installDir = $env:OXABL_INSTALL_DIR
    } elseif ($env:LOCALAPPDATA) {
        $installDir = Join-Path (Join-Path $env:LOCALAPPDATA 'oxabl') 'bin'
    } else {
        throw 'neither OXABL_INSTALL_DIR nor LOCALAPPDATA is set'
    }
    $home_ = $env:HOME
    if (-not $home_) { $home_ = $env:USERPROFILE }
    if ($env:XDG_DATA_HOME) {
        $dataDir = Join-Path $env:XDG_DATA_HOME 'oxabl'
    } elseif ($home_) {
        $dataDir = Join-Path (Join-Path (Join-Path $home_ '.local') 'share') 'oxabl'
    } else {
        throw 'neither XDG_DATA_HOME nor HOME nor USERPROFILE is set'
    }

    $work = Join-Path ([System.IO.Path]::GetTempPath()) ('oxabl-install-' + [guid]::NewGuid().ToString('N'))
    $staged = $null
    try {
        New-Item -ItemType Directory -Force -Path $installDir | Out-Null
        $installDir = (Resolve-Path -LiteralPath $installDir).ProviderPath
        $target = Join-Path $installDir $Entry
        New-Item -ItemType Directory -Force -Path $work | Out-Null

        if ($env:OXABL_VERSION) {
            $version = $env:OXABL_VERSION -replace '^v', ''
            if ($version -notmatch '^\d+\.\d+\.\d+$') { throw 'OXABL_VERSION must look like 5.2.0' }
        } else {
            $version = Get-NewestVersion $api $work
        }

        # The release must be final and carry both assets, or nothing is installed.
        $releaseFile = Join-Path $work 'release.json'
        try {
            Get-Url "$api/repos/$Repo/releases/tags/$TagPrefix$version" $releaseFile | Out-Null
        } catch {
            throw "cannot read release ${version}: $($_.Exception.Message)"
        }
        $release = (Read-Json $releaseFile)[0]
        if ($release.draft -ne $false) { throw "release $version is a draft" }
        if ($release.prerelease -ne $false) { throw "release $version is a pre-release" }
        $urlOf = {
            param([string]$Name)
            $found = @($release.assets | Where-Object { $_.name -ceq $Name })
            if ($found.Count -eq 0) { return $null }
            return $found[0].browser_download_url
        }
        $binaryUrl = & $urlOf $Asset
        $checksumUrl = & $urlOf "$Asset.sha256"
        if (-not $binaryUrl -or -not $checksumUrl) {
            throw "release $version is incomplete: it lacks $Asset or its .sha256"
        }

        $sumFile = Join-Path $work 'sum'
        Get-Url $checksumUrl $sumFile | Out-Null
        $fields = @(([System.IO.File]::ReadAllText($sumFile)) -split '\s+' | Where-Object { $_ })
        $expected = ''
        if ($fields.Count -gt 0) { $expected = $fields[0].ToLowerInvariant() }
        if ($expected -notmatch '^[0-9a-f]{64}$') { throw 'the checksum file holds no SHA-256 digest' }
        if ($fields.Count -gt 1 -and $fields[1].TrimStart('*') -cne $Asset) {
            throw "the checksum file names $($fields[1])"
        }

        $zip = Join-Path $work $Asset
        Get-Url $binaryUrl $zip | Out-Null
        if ((Get-FileSha256 $zip) -ne $expected) {
            throw 'the SHA-256 of the download does not match the release'
        }

        $staged = Join-Path $installDir ('.oxabl-install-' + [guid]::NewGuid().ToString('N') + '.exe')
        Expand-Entry $zip $staged

        # The download must run and name the version it was meant to be.
        $said = Get-VersionLine $staged
        if ($said -cne "oxabl $version") {
            throw "the downloaded binary says `"$said`", not `"oxabl $version`""
        }

        # A running oxabl.exe can be renamed but not overwritten: the old file
        # moves aside, and a later run deletes it.
        Get-ChildItem -LiteralPath $installDir -Filter '.oxabl-old-*' -Force -ErrorAction SilentlyContinue |
            ForEach-Object { Remove-Quietly $_.FullName }
        $aside = $null
        if (Test-Path -LiteralPath $target) {
            $aside = Join-Path $installDir ('.oxabl-old-' + [guid]::NewGuid().ToString('N') + '.exe')
            Move-Item -LiteralPath $target -Destination $aside -Force
        }
        try {
            Move-Item -LiteralPath $staged -Destination $target -Force
        } catch {
            if ($aside) { Move-Item -LiteralPath $aside -Destination $target -Force }
            throw "cannot replace ${target}: $($_.Exception.Message)"
        }
        $staged = $null
        Remove-Quietly $aside

        # The install record, atomically: a temporary file and one rename.
        New-Item -ItemType Directory -Force -Path $dataDir | Out-Null
        $escaped = $target.Replace('\', '\\').Replace('"', '\"')
        $text = '{"format":1,"installer":"install.ps1","path":"' + $escaped + '","version":"' + $version + '"}' + "`n"
        $record = Join-Path $dataDir 'install.json'
        $temporary = "$record.tmp." + [guid]::NewGuid().ToString('N')
        [System.IO.File]::WriteAllText($temporary, $text, (New-Object System.Text.UTF8Encoding $false))
        Move-Item -LiteralPath $temporary -Destination $record -Force

        Write-Output "oxabl $version was installed to $target"
        $onPath = @($env:PATH -split [System.IO.Path]::PathSeparator) | Where-Object { $_.TrimEnd('\', '/') -ieq $installDir.TrimEnd('\', '/') }
        if (-not $onPath) {
            Write-Output "warning: $installDir is not on your PATH. Add it, for example: [Environment]::SetEnvironmentVariable('Path', `"$installDir;`" + [Environment]::GetEnvironmentVariable('Path', 'User'), 'User')"
        }
        Write-Output 'To teach coding agents oxabl: oxabl skill install'
    } finally {
        Remove-Quietly $staged
        Remove-Quietly $work
    }
}

try {
    Install-Oxabl
} catch {
    [Console]::Error.WriteLine("error: $($_.Exception.Message)")
    if ($env:OXABL_INSTALL_DEBUG) { [Console]::Error.WriteLine($_.InvocationInfo.PositionMessage) }
    # `exit` would close the session of a user who runs the script with `iex`.
    $script = Get-Variable -Name PSCommandPath -ValueOnly -ErrorAction SilentlyContinue
    if ($script) { exit 1 }
    $global:LASTEXITCODE = 1
}
