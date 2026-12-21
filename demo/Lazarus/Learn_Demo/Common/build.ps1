# build.ps1 - build every ported Learn demo with lazbuild.
#
# Run from anywhere: paths are resolved relative to this script, so the whole
# tree can be copied to another folder or drive and still build.
#
#   powershell -ExecutionPolicy Bypass -File Common\build.ps1
#   powershell -ExecutionPolicy Bypass -File Common\build.ps1 -Only _178_Learn_PageRank
#
# Prerequisite: the Z library search paths live in the global fpc.cfg (same
# convention as the Delphi build, which relies on global library paths).
param(
    [string]$Only = ''
)

$ErrorActionPreference = 'Stop'

$root = Split-Path -Parent $PSScriptRoot

# Find lazbuild without pinning the script to one machine: PATH first, then the
# usual install folder.  Delphi builds resolve their compiler the same way.
$lazbuild = (Get-Command lazbuild.exe -ErrorAction SilentlyContinue).Source
if (-not $lazbuild) {
    $lazbuild = 'C:\lazarus\lazbuild.exe'
}

if (-not (Test-Path -LiteralPath $lazbuild)) {
    Write-Host "lazbuild not found: $lazbuild"
    exit 3
}

$projects = Get-ChildItem -LiteralPath $root -Directory |
    Where-Object { $_.Name -like '_*_Learn_*' } |
    ForEach-Object { Get-ChildItem -LiteralPath $_.FullName -Filter '*.lpi' -File } |
    Sort-Object Name

if ($Only -ne '') {
    $projects = $projects | Where-Object { $_.BaseName -eq $Only }
}

if (-not $projects) {
    Write-Host 'no project files found'
    exit 3
}

$failed = 0
$ok = 0
foreach ($p in $projects) {
    Push-Location -LiteralPath $p.DirectoryName
    try {
        $out = & $lazbuild $p.Name 2>&1
        if ($LASTEXITCODE -eq 0) {
            $ok++
            Write-Host ("OK   " + $p.BaseName)
        }
        else {
            $failed++
            Write-Host ("FAIL " + $p.BaseName)
            $out | Select-String -Pattern 'Error|Fatal' | Select-Object -Last 6 | ForEach-Object { Write-Host ('     ' + $_.Line) }
        }
    }
    finally {
        Pop-Location
    }
}

Write-Host ("built=$ok failed=$failed")
if ($failed -gt 0) { exit 1 }
exit 0
