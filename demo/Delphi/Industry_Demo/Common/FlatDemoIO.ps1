<#
  FlatDemoIO.ps1 - move per-run files from data\<demo>\ beside the executable.

  Scope is deliberately narrow: only the six boilerplate sites every demo in
  this suite was generated from are rewritten.

    .dpr  : DirName := DemoDataDir(...) / DemoEnsureDir / three TPath.Combine
            header sentence about $(ZNET_DCU) and the --selftest description
    .pas  : TPath.Combine(FOutputDir, '<name>.<ext>')  ->  DemoOutFile(...)
            the 'data 目录权限' failure caption

  Nothing else is touched: no layout, no arithmetic, no caption text beyond that
  one status line.  Anything the rules cannot classify is reported, never
  guessed at, so it can be handled by hand.

  Usage:
    powershell -ExecutionPolicy Bypass -File Common\FlatDemoIO.ps1 -DryRun
    powershell -ExecutionPolicy Bypass -File Common\FlatDemoIO.ps1
#>
[CmdletBinding()]
param(
  [string] $Root = 'S:\Industry_Demo',
  [switch] $DryRun
)

$ErrorActionPreference = 'Stop'

function Read-Source([string] $Path) {
  $bytes = [System.IO.File]::ReadAllBytes($Path)
  $hasBom = ($bytes.Length -ge 3 -and $bytes[0] -eq 0xEF -and
             $bytes[1] -eq 0xBB -and $bytes[2] -eq 0xBF)
  $text = [System.Text.Encoding]::UTF8.GetString($bytes)
  if ($hasBom) { $text = $text.Substring(1) }
  return [pscustomobject]@{ Text = $text; Bom = $hasBom }
}

function Write-Source([string] $Path, [string] $Text, [bool] $Bom) {
  $enc = New-Object System.Text.UTF8Encoding($Bom)
  [System.IO.File]::WriteAllText($Path, $Text, $enc)
}

$nl = "`r`n"

$dprTripleOld = @"
  DirName := DemoDataDir('__NAME__');
  DemoEnsureDir(DirName);
  Preview := TPath.Combine(DirName, 'preview.png');
  Ui := TPath.Combine(DirName, 'ui.jpg');
  Report := TPath.Combine(DirName, 'selftest.txt');
"@ -replace "`r?`n", $nl

$dprTripleNew = @"
  Preview := DemoOutFile('preview', '.png');
  Ui := DemoOutFile('ui', '.jpg');
  Report := DemoOutFile('selftest', '.txt');
"@ -replace "`r?`n", $nl

$headOld1 = '  The binary goes to ..\Binary, intermediate .dcu files to $(ZNET_DCU).'
$headNew1 = @"
  The binary goes to ..\Binary, intermediate .dcu files to ..\Temp\dcu.
  Every file a run produces sits beside the executable and is named
  <exe base>_<description>.<ext>, so the folder can be copied as a whole.
"@ -replace "`r?`n", $nl

$headOld2 = '    --selftest        render, write preview.png + ui.jpg + selftest.txt, exit'
$headNew2 = @"
    --selftest        render, write <exe>_preview.png + <exe>_ui.jpg +
                      <exe>_selftest.txt, exit
"@ -replace "`r?`n", $nl

$report = New-Object System.Collections.Generic.List[string]
$changedFiles = 0
$leftOvers = New-Object System.Collections.Generic.List[string]

$dirs = Get-ChildItem -LiteralPath $Root -Directory |
        Where-Object { $_.Name -match '^_\d{3}_' } | Sort-Object Name

foreach ($dir in $dirs) {
  $name = $dir.Name
  $demoTouched = 0

  foreach ($file in (Get-ChildItem -LiteralPath $dir.FullName -File |
                     Where-Object { $_.Extension -in '.pas', '.dpr' } |
                     Sort-Object Name)) {

    $src = Read-Source $file.FullName
    $text = $src.Text
    $before = $text
    $notes = New-Object System.Collections.Generic.List[string]

    if ($file.Extension -eq '.dpr') {
      $triple = $dprTripleOld -replace '__NAME__', [regex]::Escape($name)
      $triple = $triple -replace '\\', '\\'
      if ($text -match $triple) {
        $text = [regex]::Replace($text, $triple, $dprTripleNew.Replace('$', '$$'))
        $notes.Add('dpr:selftest-paths')
      }
      if ($text.Contains($headOld1)) { $text = $text.Replace($headOld1, $headNew1); $notes.Add('dpr:header-dcu') }
      if ($text.Contains($headOld2)) { $text = $text.Replace($headOld2, $headNew2); $notes.Add('dpr:header-switch') }
      $text = $text.Replace('  DirName, Preview, Ui, Report: string;', '  Preview, Ui, Report: string;')
    }
    else {
      $rx = [regex] "TPath\.Combine\(FOutputDir,\s*'([^']+)\.([A-Za-z0-9]+)'\)"
      $hits = $rx.Matches($text)
      if ($hits.Count -gt 0) {
        $text = $rx.Replace($text, { param($m) "DemoOutFile('$($m.Groups[1].Value)', '.$($m.Groups[2].Value)')" })
        foreach ($h in $hits) { $notes.Add("pas:$($h.Groups[1].Value).$($h.Groups[2].Value)") }
      }
      $rx2 = [regex] "TPath\.Combine\(DirName,\s*'([^']+)\.([A-Za-z0-9]+)'\)"
      $hits2 = $rx2.Matches($text)
      if ($hits2.Count -gt 0) {
        $text = $rx2.Replace($text, { param($m) "DemoOutFile('$($m.Groups[1].Value)', '.$($m.Groups[2].Value)')" })
        foreach ($h in $hits2) { $notes.Add("pas-dir:$($h.Groups[1].Value).$($h.Groups[2].Value)") }
      }
      if ($text.Contains('data 目录权限')) {
        $text = $text.Replace('data 目录权限', 'exe 所在目录的写入权限')
        $notes.Add('pas:status-caption')
      }
    }

    if ($text -ne $before) {
      $changedFiles++
      $demoTouched++
      $report.Add(('{0,-34} {1,-42} {2}' -f $name, $file.Name, ($notes -join ',')))
      if (-not $DryRun) { Write-Source $file.FullName $text $src.Bom }
    }

    if ($file.Extension -eq '.pas') {
      foreach ($line in ($text -split "`n")) {
        if ($line -match 'TPath\.Combine\(FOutputDir' -or $line -match 'DemoDataDir\(') {
          $leftOvers.Add(('{0,-34} {1}' -f $name, $line.Trim()))
        }
      }
    }
  }

  if ($demoTouched -eq 0) { $report.Add(('{0,-34} {1}' -f $name, '(no boilerplate site found)')) }
}

$logDir = Join-Path $Root 'Temp'
if (-not (Test-Path -LiteralPath $logDir)) { New-Item -ItemType Directory -Path $logDir | Out-Null }
$logName = if ($DryRun) { 'flatio_dryrun.txt' } else { 'flatio_apply.txt' }
$report | Set-Content -LiteralPath (Join-Path $logDir $logName) -Encoding UTF8

Write-Output ("demo dirs   : {0}" -f $dirs.Count)
Write-Output ("files ahead : {0}" -f $changedFiles)
Write-Output ("mode        : {0}" -f $(if ($DryRun) { 'dry run' } else { 'applied' }))
Write-Output ("report      : S:\Industry_Demo\Temp\$logName")
Write-Output ("leftovers   : {0}" -f $leftOvers.Count)
$leftOvers | Select-Object -First 40 | ForEach-Object { Write-Output $_ }
