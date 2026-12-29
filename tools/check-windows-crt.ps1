# Check the C runtime linkage, the absence of redistributable DLLs, and that
# only kernel32.dll and the C runtime load at start: Winsock is delay-loaded.
param(
    [Parameter(Mandatory)][ValidateSet('static', 'ucrt')][string] $Runtime,
    [Parameter(Mandatory)][string[]] $Files
)

$ErrorActionPreference = 'Stop'
$dumpbin = Get-Command dumpbin.exe -CommandType Application -ErrorAction SilentlyContinue
if (-not $dumpbin) {
    $vswhere = "${env:ProgramFiles(x86)}\Microsoft Visual Studio\Installer\vswhere.exe"
    $dumpbin = & $vswhere -latest -products '*' -find 'VC\Tools\MSVC\**\bin\Host*\*\dumpbin.exe' |
        Select-Object -First 1
    if (-not $dumpbin) { throw 'Could not find dumpbin.exe in Visual Studio.' }
}

foreach ($file in $Files) {
    $output = & $dumpbin /nologo /dependents $file
    if ($LASTEXITCODE -ne 0) { throw "dumpbin failed for ${file}: $output" }
    # dumpbin lists the DLLs loaded at start, then those loaded on first use.
    $imports = @()
    $delayed = @()
    $delay = $false
    foreach ($line in $output) {
        if ($line -match 'following( delay load)? dependencies') {
            $delay = [bool] $Matches[1]
        } elseif ($line -match '^\s+(\S+\.dll)\s*$') {
            if ($delay) { $delayed += $Matches[1] } else { $imports += $Matches[1] }
        }
    }
    if (-not $imports) { throw "No DLL imports found in $file." }
    $other = @($imports | Where-Object { $_ -ne 'KERNEL32.dll' })
    if ($Runtime -eq 'ucrt') {
        if (-not $other) { throw "$file does not import the system UCRT." }
        $other = $other -notmatch '^(ucrtbase|api-ms-win-crt-.+)\.dll$'
    }
    if ($other) { throw "Unexpected DLLs in $file ($Runtime): $($other -join ', ')" }
    $other = @($delayed | Where-Object { $_ -ne 'WS2_32.dll' })
    if ($other) { throw "Unexpected delay-loaded DLLs in ${file}: $($other -join ', ')" }
}
