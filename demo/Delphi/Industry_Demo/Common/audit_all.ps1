<#
  audit_all.ps1 - run audit_ui.ps1 over every 1400-family executable.

  The list comes from the executable folder, not from a hand-written table, so
  a demo added later is audited automatically. One .txt per exe lands in the
  output folder; a summary line per exe is printed as the sweep proceeds.

  Usage:
    powershell -ExecutionPolicy Bypass -File audit_all.ps1 -OutDir V:\_ui_audit\raw
    powershell -ExecutionPolicy Bypass -File audit_all.ps1 -Filter '^_14[5-9]'
#>
[CmdletBinding()]
param(
    [string]$BinaryDir = 'V:\Binary',
    [Parameter(Mandatory = $true)][string]$OutDir,
    [string]$Filter = '^_14[0-9][0-9]_',
    [string]$Sizes = '1180x860,1024x720,900x640',
    [string]$Harness = ''
)

$ErrorActionPreference = 'Stop'
if (-not $Harness) { $Harness = Join-Path $PSScriptRoot 'audit_ui.ps1' }
New-Item -ItemType Directory -Force -Path $OutDir | Out-Null

$exes = Get-ChildItem -LiteralPath $BinaryDir -Filter '*.exe' -File |
    Where-Object { $_.BaseName -match $Filter } | Sort-Object BaseName

"auditing $($exes.Count) executable(s)"

foreach ($e in $exes) {
    # A demo that hung in the previous pass must not shadow the next one's port.
    Get-Process -Name $e.BaseName -ErrorAction SilentlyContinue | Stop-Process -Force
    $out = & powershell -ExecutionPolicy Bypass -File $Harness -Exe $e.FullName -OutDir $OutDir -Sizes $Sizes 2>&1
    $line = ($out | Where-Object { $_ -match 'issue\(s\)|no window' }) -join ' | '
    if (-not $line) { $line = 'no output' }
    "{0,-34} {1}" -f $e.BaseName, $line
}

'--- summary ---'
$txts = Get-ChildItem -LiteralPath $OutDir -Filter '*.txt'
$bad = 0
foreach ($t in $txts) {
    $body = Get-Content -LiteralPath $t.FullName -Raw
    if ($body -match 'RESULT no visible') { $bad++; continue }
    $n = ([regex]::Matches($body, '(?m)^  (OUT|OVERLAP) ')).Count
    if ($n -gt 0) {
        $bad++
        "{0}: {1} geometry finding(s)" -f $t.BaseName, $n
    }
}
"files with findings or startup failure: $bad of $($txts.Count)"
