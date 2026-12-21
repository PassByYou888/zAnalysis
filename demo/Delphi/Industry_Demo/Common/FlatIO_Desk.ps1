<#
  FlatIO_Desk.ps1 - second generation of the flat-file convention.

  The 311..378 desks keep their own OutDir helper instead of the shared VCL
  host, so they need the same rule applied through a different door:

    OutDir / FOutDir  ->  DemoExeDir            (no data\<demo> folder at all)
    <dir> + 'name.ext' ->  DemoOutFile('name', '.ext')
    'selftest_error.txt' -> DemoOutFile('selftest_error', '.txt')

  IndustryDemo.Files is added to the uses clause so the two helpers are in
  scope.  Only those sites are touched; layout, arithmetic and captions stay.

  Usage:
    powershell -ExecutionPolicy Bypass -File Common\FlatIO_Desk.ps1 -DryRun
#>
[CmdletBinding()]
param(
  [string] $Root = 'S:\Industry_Demo',
  [switch] $DryRun
)

$ErrorActionPreference = 'Stop'
$nl = "`r`n"

function Read-Source([string] $Path) {
  $bytes = [System.IO.File]::ReadAllBytes($Path)
  $hasBom = ($bytes.Length -ge 3 -and $bytes[0] -eq 0xEF -and
             $bytes[1] -eq 0xBB -and $bytes[2] -eq 0xBF)
  $text = [System.Text.Encoding]::UTF8.GetString($bytes)
  if ($hasBom) { $text = $text.Substring(1) }
  [pscustomobject]@{ Text = $text; Bom = $hasBom }
}

function Write-Source([string] $P, [string] $T, [bool] $B) {
  [System.IO.File]::WriteAllText($P, $T, (New-Object System.Text.UTF8Encoding($B)))
}

$notes = New-Object System.Collections.Generic.List[string]
$report = New-Object System.Collections.Generic.List[string]
$changed = 0

$dirs = Get-ChildItem -LiteralPath $Root -Directory |
        Where-Object { $_.Name -match '^_\d{3}_' } | Sort-Object Name

foreach ($dir in $dirs) {
  $dprPath = Join-Path $dir.FullName ($dir.Name + '.dpr')
  if (-not (Test-Path -LiteralPath $dprPath)) { continue }

  $dprSrc = Read-Source $dprPath
  if ($dprSrc.Text -notmatch 'function OutDir: string') { continue }   # other family

  $touched = New-Object System.Collections.Generic.List[string]

  # ---------- .dpr ----------
  $t = $dprSrc.Text
  $before = $t
  if ($t -notmatch 'IndustryDemo\.Files') {
    $t = [regex]::Replace($t, "(?m)^uses$nl", "uses$nl  IndustryDemo.Files,$nl", 1)
  }
  $oldOut = "  Result := TPath.Combine(ExtractFilePath(ParamStr(0)), 'data\' + DemoFolder);$nl  ForceDirectories(Result);"
  $newOut = "  { Every file a run produces sits beside the executable. }$nl  Result := DemoExeDir;"
  if ($t.Contains($oldOut)) { $t = $t.Replace($oldOut, $newOut) }

  foreach ($pair in @(@('preview.png','preview','.png'), @('ui.jpg','ui','.jpg'), @('selftest.txt','selftest','.txt'))) {
    $a = "TPath.Combine(Dir, '$($pair[0])')"
    if ($t.Contains($a)) { $t = $t.Replace($a, "DemoOutFile('$($pair[1])', '$($pair[2])')") }
    $b = "TPath.Combine(OutDir, '$($pair[0])')"
    if ($t.Contains($b)) { $t = $t.Replace($b, "DemoOutFile('$($pair[1])', '$($pair[2])')") }
  }
  $t = [regex]::Replace($t, "TPath\.Combine\(ExtractFilePath\(ParamStr\(0\)\),\s*'selftest_error\.txt'\)",
                            "DemoOutFile('selftest_error', '.txt')")
  $headOld = '    --selftest        render, write preview.png + ui.jpg + selftest.txt, exit'
  $headNew = "    --selftest        render, write <exe>_preview.png + <exe>_ui.jpg +$nl                      <exe>_selftest.txt, exit"
  if ($t.Contains($headOld)) { $t = $t.Replace($headOld, $headNew) }

  if ($t -ne $before) {
    $changed++; $touched.Add('dpr')
    if (-not $DryRun) { Write-Source $dprPath $t $dprSrc.Bom }
  }
  foreach ($m in [regex]::Matches($t, "TPath\.Combine\(ExtractFilePath")) { $notes.Add("$($dir.Name) dpr leftover: $($m.Value)") }
  foreach ($m in [regex]::Matches($t, "'data\\'")) { $notes.Add("$($dir.Name) dpr still builds a data folder") }

  # ---------- forms ----------
  foreach ($f in (Get-ChildItem -LiteralPath $dir.FullName -File -Filter '*.pas')) {
    $src = Read-Source $f.FullName
    $u = $src.Text
    $b2 = $u
    if ($u -notmatch 'IndustryDemo\.Files') {
      $u = [regex]::Replace($u, "(?m)^uses$nl", "uses$nl  IndustryDemo.Files,$nl", 1)
    }
    $oldF = "FOutDir := TPath.Combine(ExtractFilePath(ParamStr(0)),$nl    'data\' + DemoFolder);$nl  ForceDirectories(FOutDir);"
    if ($u.Contains($oldF)) { $u = $u.Replace($oldF, "FOutDir := DemoExeDir;") }
    # same assignment written on one line (the second half of this family)
    $oneLine = "  FOutDir := TPath.Combine(ExtractFilePath(ParamStr(0)), 'data\' + DemoFolder);$nl  ForceDirectories(FOutDir);"
    if ($u.Contains($oneLine)) { $u = $u.Replace($oneLine, "  FOutDir := DemoExeDir;") }
    $rx = [regex] "TPath\.Combine\(FOutDir,\s*'([^']+)\.([A-Za-z0-9]+)'\)"
    if ($rx.IsMatch($u)) {
      $u = $rx.Replace($u, { param($m) "DemoOutFile('$($m.Groups[1].Value)', '.$($m.Groups[2].Value)')" })
    }
    if ($u.Contains('data 目录权限')) { $u = $u.Replace('data 目录权限', 'exe 所在目录的写入权限') }
    if ($u -ne $b2) {
      $changed++; $touched.Add($f.Name)
      if (-not $DryRun) { Write-Source $f.FullName $u $src.Bom }
    }
    foreach ($m in [regex]::Matches($u, "TPath\.Combine\(FOutDir")) { $notes.Add("$($dir.Name) $($f.Name) FOutDir leftover") }
  }

  $report.Add(('{0,-30} {1}' -f $dir.Name, ($touched -join ', ')))
}

$logDir = Join-Path $Root 'Temp'
if (-not (Test-Path -LiteralPath $logDir)) { New-Item -ItemType Directory -Path $logDir | Out-Null }
$logName = if ($DryRun) { 'flatdesk_dryrun.txt' } else { 'flatdesk_apply.txt' }
$report | Set-Content -LiteralPath (Join-Path $logDir $logName) -Encoding UTF8

Write-Output ("files ahead : {0}" -f $changed)
Write-Output ("mode        : {0}" -f $(if ($DryRun) { 'dry run' } else { 'applied' }))
Write-Output ("report      : S:\Industry_Demo\Temp\$logName")
Write-Output ("leftovers   : {0}" -f $notes.Count)
$notes | Select-Object -First 30 | ForEach-Object { Write-Output $_ }
