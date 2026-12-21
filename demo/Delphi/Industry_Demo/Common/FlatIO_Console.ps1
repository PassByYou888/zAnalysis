<#
  FlatIO_Console.ps1 - flat file rule for the inspection-console generation
  (379..454 plus the three bench demos at the end of the range).

  This generation keeps its own OutDir string in the .dpr and its own FDataDir
  in the form, and its page writer takes a *folder*.  The rule is the same as
  everywhere else in the suite:

      OutDir / FDataDir / FPhotoDir -> DemoExeDir
      <dir> + 'name.ext'            -> DemoOutFile('name', '.ext')
      SavePages(<dir>)             -> SavePages(<dir><exe base>_)  so the pages
                                      land as <exe>_page1.png and friends

  Only those sites are rewritten.  Anything the rules cannot classify is
  reported as a leftover and left alone.

  Usage: powershell -ExecutionPolicy Bypass -File Common\FlatIO_Console.ps1 [-DryRun]
#>
[CmdletBinding()]
param(
  [string] $Root = 'S:\Industry_Demo',
  [switch] $DryRun
)

$ErrorActionPreference = 'Stop'
$nl = "`r`n"

function Read-Source([string] $P) {
  $bytes = [System.IO.File]::ReadAllBytes($P)
  $bom = ($bytes.Length -ge 3 -and $bytes[0] -eq 0xEF -and $bytes[1] -eq 0xBB -and $bytes[2] -eq 0xBF)
  $text = [System.Text.Encoding]::UTF8.GetString($bytes)
  if ($bom) { $text = $text.Substring(1) }
  [pscustomobject]@{ Text = $text; Bom = $bom }
}

function Write-Source([string] $P, [string] $T, [bool] $B) {
  [System.IO.File]::WriteAllText($P, $T, (New-Object System.Text.UTF8Encoding($B)))
}

function Add-Uses([string] $T) {
  if ($T -match 'IndustryDemo\.Files') { return $T }
  return [regex]::Replace($T, "(?m)^uses$nl", "uses$nl  IndustryDemo.Files,$nl", 1)
}

$report = New-Object System.Collections.Generic.List[string]
$left   = New-Object System.Collections.Generic.List[string]
$changed = 0

$dirs = Get-ChildItem -LiteralPath $Root -Directory |
        Where-Object { $_.Name -match '^_\d{3}_' } | Sort-Object Name

foreach ($dir in $dirs) {
  $dpr = Join-Path $dir.FullName ($dir.Name + '.dpr')
  if (-not (Test-Path -LiteralPath $dpr)) { continue }
  $src = Read-Source $dpr
  # this generation declares OutDir (or already calls SavePages); the other
  # families in the suite do not, so the gate keeps them out of the rules below
  if ($src.Text -notmatch 'SavePages|OutDir') { continue }

  $touched = New-Object System.Collections.Generic.List[string]

  $t = Add-Uses $src.Text
  $before = $t
  $t = [regex]::Replace($t, "(?m)^  (OutDir|Dir) := TPath\.Combine\(ExtractFilePath\(ParamStr\(0\)\), 'data\\' \+ [^;]*\);$nl  ForceDirectories\(\1\);",
                        "  { Every file a run produces sits beside the executable. }$nl  `$1 := DemoExeDir;")
  $t = [regex]::Replace($t, "(?m)^  (OutDir|Dir) := TPath\.Combine\(ExtractFilePath\(ParamStr\(0\)\), 'data\\' \+ [^;]*\);",
                        "  `$1 := DemoExeDir;")
  $t = [regex]::Replace($t, "TPath\.Combine\((OutDir|Dir),\s*'([^']+)\.([A-Za-z0-9]+)'\)",
                        { param($m) "DemoOutFile('$($m.Groups[2].Value)', '.$($m.Groups[3].Value)')" })
  $t = $t.Replace('SavePages(OutDir)', "SavePages(DemoOutFile('', ''))")
  if ($t -ne $before) { $changed++; $touched.Add('dpr'); if (-not $DryRun) { Write-Source $dpr $t $src.Bom } }

  foreach ($f in (Get-ChildItem -LiteralPath $dir.FullName -File -Filter '*.pas')) {
    $s = Read-Source $f.FullName
    $u = Add-Uses $s.Text
    $b = $u
    $u = $u.Replace("  FDataDir := TPath.Combine(ExtractFilePath(ParamStr(0)), 'data\' + DemoFolder + '\photos');", "  FDataDir := DemoExeDir;")
    $u = [regex]::Replace($u, "(?m)^  (FDataDir|FPhotoDir|Dir) := TPath\.Combine\(ExtractFilePath\(ParamStr\(0\)\), 'data\\' \+ DemoFolder( \+ '\\\\photos')?\);", "  `$1 := DemoExeDir;")
    $u = [regex]::Replace($u, "(?m)^  FPhotoDir := TPath\.Combine\(FDataDir, 'photos'\);", "  FPhotoDir := DemoExeDir;")
    # only this demo's own photographs may be read: they are named
    # <exe base>_photos_<name>.jpg and sit beside the executable
    $u = $u.Replace('Paths := TDirectory.GetFiles(FPhotoDir);', "Paths := TDirectory.GetFiles(FPhotoDir, DemoExeBase + '_photos_*');")
    $u = [regex]::Replace($u, "TPath\.Combine\((FDataDir|Dir|FPhotoDir),\s*'([^']+)\.([A-Za-z0-9]+)'\)",
                          { param($m) "DemoOutFile('$($m.Groups[2].Value)', '.$($m.Groups[3].Value)')" })
    # the page writer now takes the file prefix, not the folder
    $u = $u.Replace("  ForceDirectories(ADir);$nl", '')
    $u = $u.Replace("TPath.Combine(ADir, Format('page%d.png', [I + 1]))", "ADir + Format('page%d.png', [I + 1])")
    $u = [regex]::Replace($u, "TPath\.Combine\(ADir,\s*'([^']+)'\)", { param($m) "ADir + '$($m.Groups[1].Value)'" })
    if ($u -ne $b) { $changed++; $touched.Add($f.Name); if (-not $DryRun) { Write-Source $f.FullName $u $s.Bom } }

    foreach ($line in ($u -split "`n")) {
      if ($line -match "'data\\'" -or $line -match 'TPath\.Combine\(FDataDir' -or $line -match 'TPath\.Combine\(ADir') {
        $left.Add(('{0,-30} {1}  {2}' -f $dir.Name, $f.Name, $line.Trim()))
      }
    }
  }
  foreach ($line in ($t -split "`n")) {
    if ($line -match "'data\\'" -or $line -match 'TPath\.Combine\(OutDir') {
      $left.Add(('{0,-30} dpr  {1}' -f $dir.Name, $line.Trim()))
    }
  }

  if ($touched.Count -gt 0) { $report.Add(('{0,-30} {1}' -f $dir.Name, ($touched -join ', '))) }
}

$logDir = Join-Path $Root 'Temp'
if (-not (Test-Path -LiteralPath $logDir)) { New-Item -ItemType Directory -Path $logDir | Out-Null }
$name = if ($DryRun) { 'flatcon_dryrun.txt' } else { 'flatcon_apply.txt' }
$report | Set-Content -LiteralPath (Join-Path $logDir $name) -Encoding UTF8
$left   | Set-Content -LiteralPath (Join-Path $logDir ($name -replace '\.txt$', '_left.txt')) -Encoding UTF8

Write-Output ("files ahead : {0}" -f $changed)
Write-Output ("mode        : {0}" -f $(if ($DryRun) { 'dry run' } else { 'applied' }))
Write-Output ("leftovers   : {0}" -f $left.Count)
$left | Select-Object -First 20 | ForEach-Object { Write-Output $_ }
