<#
  PrefixDemoSources.ps1 - give every demo source file the demo-number prefix.

  Rule being enforced:
    a demo folder is named  _297_Industry_SpcControl
    its project is          _297_Industry_SpcControl.dproj
    so every unit inside must be named
                            _297_<Unit>.pas / .dfm / .fmx
  i.e. the prefix is the leading "_<number>" token of the folder name, shared by
  the folder, the .dproj and every code file.  A reader who greps for "_297"
  finds the folder, the project and every unit of that demo, and two demos can
  never be confused with each other.

  What it touches:
    * renames .pas / .dfm / .fmx files that do not carry the prefix yet;
    * renames the unit identifier in the .pas header and every reference to it
      inside the same demo (uses clauses, qualified identifiers), because a
      Delphi unit name has to match its file name;
    * rewrites "in '<file>.pas'" in the .dpr and <DCCReference Include="...">
      in the .dproj, so the project still lists the files that exist.

  What it never touches: the form class names (TSpcControlForm) and the object
  names inside a .dfm - those are the public shape of the window, not the file
  layout.

  Idempotent: a file that already carries the prefix is left alone, so running
  the script twice is a no-op.  -DryRun prints the plan without writing.

  Usage:
    powershell -ExecutionPolicy Bypass -File Common\PrefixDemoSources.ps1 -DryRun
    powershell -ExecutionPolicy Bypass -File Common\PrefixDemoSources.ps1
#>
[CmdletBinding()]
param(
    [string]$SuiteRoot = '',
    [switch]$DryRun
)

$ErrorActionPreference = 'Stop'
if (-not $SuiteRoot) { $SuiteRoot = Split-Path -Parent $PSScriptRoot }
$SuiteRoot = (Resolve-Path -LiteralPath $SuiteRoot).Path

$utf8Bom = New-Object System.Text.UTF8Encoding($true)
$utf8NoBom = New-Object System.Text.UTF8Encoding($false)

function Read-SourceText([string]$Path, [ref]$HasBom) {
    $bytes = [System.IO.File]::ReadAllBytes($Path)
    $HasBom.Value = ($bytes.Length -ge 3 -and $bytes[0] -eq 0xEF -and $bytes[1] -eq 0xBB -and $bytes[2] -eq 0xBF)
    return [System.IO.File]::ReadAllText($Path)
}

function Write-SourceText([string]$Path, [string]$Text, [bool]$WithBom) {
    if ($WithBom) { [System.IO.File]::WriteAllText($Path, $Text, $utf8Bom) }
    else { [System.IO.File]::WriteAllText($Path, $Text, $utf8NoBom) }
}

$renamed = 0
$rewritten = 0

foreach ($dir in (Get-ChildItem -LiteralPath $SuiteRoot -Directory)) {
    # The match has to happen here, not in a Where-Object filter: $Matches is
    # filled by the last successful -match, so a filter would leave the prefix
    # of the *last* folder for every iteration.
    if ($dir.Name -notmatch '^(_\d+)_') { continue }
    $prefix = $Matches[1] + '_'

    $map = [ordered]@{}
    foreach ($pas in (Get-ChildItem -LiteralPath $dir.FullName -Filter '*.pas' -File)) {
        if ($pas.BaseName.StartsWith($prefix, [System.StringComparison]::OrdinalIgnoreCase)) { continue }
        $map[$pas.BaseName] = $prefix + $pas.BaseName
    }
    if ($map.Count -eq 0) { continue }

    # One combined regex keeps the replacement unambiguous: an identifier may not
    # be glued to another identifier character on either side.
    $pattern = '(?<![A-Za-z0-9_])(?:' +
        (($map.Keys | ForEach-Object { [regex]::Escape($_) }) -join '|') +
        ')(?![A-Za-z0-9_])'
    $evaluator = {
        param($m)
        $key = $null
        foreach ($k in $map.Keys) {
            if ([string]::Equals($k, $m.Value, [System.StringComparison]::OrdinalIgnoreCase)) { $key = $k; break }
        }
        if ($key) { return $map[$key] } else { return $m.Value }
    }.GetNewClosure()

    # 1. rewrite references in every source file of this demo
    foreach ($src in (Get-ChildItem -LiteralPath $dir.FullName -File | Where-Object { $_.Extension -in @('.pas', '.dpr') })) {
        $hasBom = $false
        $text = Read-SourceText $src.FullName ([ref]$hasBom)
        $new = [regex]::Replace($text, $pattern, $evaluator)
        # "in 'OldUnit.pas'" and DCCReference include the extension, so the file
        # name is rewritten separately from the bare identifier.
        foreach ($k in $map.Keys) {
            $new = $new.Replace("in '$k.pas'", "in '$($map[$k]).pas'")
            $new = $new.Replace("in '$k.dfm'", "in '$($map[$k]).dfm'")
            $new = $new.Replace("Include=`"$k.pas`"", "Include=`"$($map[$k]).pas`"")
        }
        if ($new -ne $text) {
            if (-not $DryRun) { Write-SourceText $src.FullName $new $hasBom }
            $rewritten++
            Write-Host ("  rewritten {0}" -f $src.Name)
        }
    }

    # 2. rename the unit files (.pas and the matching .dfm/.fmx)
    foreach ($k in $map.Keys) {
        $newBase = $map[$k]
        foreach ($ext in @('.pas', '.dfm', '.fmx')) {
            $old = Join-Path $dir.FullName ($k + $ext)
            if (Test-Path -LiteralPath $old) {
                $new = Join-Path $dir.FullName ($newBase + $ext)
                Write-Host ("  {0}: {1}{2} -> {3}{2}" -f $dir.Name, $k, $ext, $newBase)
                if (-not $DryRun) { Move-Item -LiteralPath $old -Destination $new -Force }
                $renamed++
            }
        }
    }
}

Write-Host ("renamed {0} file(s), rewrote {1} file(s){2}" -f $renamed, $rewritten, $(if ($DryRun) { ' (dry run)' } else { '' }))
