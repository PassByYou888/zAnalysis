<#
  FlatIO_Photos.ps1 - last loose end: sample photographs addressed by absolute
  path (V:\RealSamples, V:\Binary\data\...) or by a DataDir string.

  A demo folder must run from anywhere, so every file it opens has one address:

      <exe dir><exe base>_photos_<name>.<ext>

  Rules:
    'V:\...\<name>.<ext>'            -> DemoOutFile('photos_<name>', '.<ext>')
    '..\..\RealSamples\<name>.<ext>' -> DemoOutFile('photos_<name>', '.<ext>')
    'V:\Binary\data\<demo>\boot_trace.txt' -> DemoOutFile('boot_trace', '.txt')
    DataDir := TPath.Combine(..., 'data\<demo>');  -> DataDir := DemoExeDir;
    TPath.Combine(DataDir, 'name.ext')             -> DemoOutFile('name', '.ext')
    SavePages(DataDir)                             -> SavePages(DemoOutFile('', ''))

  Usage: powershell -ExecutionPolicy Bypass -File Common\FlatIO_Photos.ps1 [-DryRun]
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

$report = New-Object System.Collections.Generic.List[string]
$left   = New-Object System.Collections.Generic.List[string]
$changed = 0

$dirs = Get-ChildItem -LiteralPath $Root -Directory |
        Where-Object { $_.Name -match '^_\d{3}_' } | Sort-Object Name

foreach ($dir in $dirs) {
  $touched = New-Object System.Collections.Generic.List[string]

  foreach ($f in (Get-ChildItem -LiteralPath $dir.FullName -File -Include *.pas, *.dpr)) {
    $src = Read-Source $f.FullName
    $t = $src.Text
    $before = $t

    # the helpers live in the shared unit; add it before the first use
    if ($t -match 'DemoOutFile|DemoExeDir' -and $t -notmatch 'IndustryDemo\.Files') {
      $t = [regex]::Replace($t, "(?m)^uses$nl", "uses$nl  IndustryDemo.Files,$nl", 1)
    }

    # an image addressed by absolute path, or by a walk out of the tree
    $t = [regex]::Replace($t, "'(?:V:\\[^']*|\.\.\\\.\.\\RealSamples)\\([^\\']+)\.(jpg|jpeg|png|bmp)'",
                          { param($m) "DemoOutFile('photos_$($m.Groups[1].Value)', '.$($m.Groups[2].Value)')" })

    # the run trace that used to live on the build machine
    $t = [regex]::Replace($t, "'V:\\Binary\\data\\[^']*\\([^\\']+)\.txt'",
                          { param($m) "DemoOutFile('$($m.Groups[1].Value)', '.txt')" })
    # base run trace, any extension, with or without a sub folder in the path
    $t = [regex]::Replace($t, "'V:\\Binary\\data\\(?:[^']*\\)?([^\\']+)\.(txt|log)'", {
      param($m)
      $n = $m.Groups[1].Value -replace '^_\d{3}_', ''
      "DemoOutFile('$n', '.$($m.Groups[2].Value)')"
    })
    # a trace path glued together from a folder constant
    $t = $t.Replace("TFile.AppendAllText('V:\Binary\data\' + DemoFolder + '\trace.txt'", "TFile.AppendAllText(DemoOutFile('trace', '.txt')")
    $t = $t.Replace("TFile.WriteAllText('V:\Binary\data\' + DemoFolder + '\trace.txt'", "TFile.WriteAllText(DemoOutFile('trace', '.txt')")

    # the folder variable this generation keeps
    $t = [regex]::Replace($t, "(?m)^  DataDir := TPath\.Combine\(ExtractFilePath\(ParamStr\(0\)\), 'data\\[^']*'\);", "  DataDir := DemoExeDir;")
    # the same assignment wherever it sits, under any of the four names the
    # generators used
    $t = [regex]::Replace($t, "(Dir|DataDir|OutDir|FDataDir|FOutDir) := TPath\.Combine\(ExtractFilePath\(ParamStr\(0\)\), 'data\\[^']*'\);", "`$1 := DemoExeDir;")
    $t = [regex]::Replace($t, "TPath\.Combine\(ExtractFilePath\(ParamStr\(0\)\), 'data\\' \+ DemoFolder \+ '\\([^']+)\.(\w+)'\)",
                          { param($m) "DemoOutFile('photos_$($m.Groups[1].Value)', '.$($m.Groups[2].Value)')" })
    $t = [regex]::Replace($t, "TPath\.Combine\(DataDir,\s*'([^']+)\.([A-Za-z0-9]+)'\)",
                          { param($m) "DemoOutFile('$($m.Groups[1].Value)', '.$($m.Groups[2].Value)')" })
    $t = [regex]::Replace($t, "TPath\.Combine\((Dir|FOutDir|FDataDir),\s*'([^']+)\.([A-Za-z0-9]+)'\)",
                          { param($m) "DemoOutFile('$($m.Groups[2].Value)', '.$($m.Groups[3].Value)')" })
    $t = $t.Replace('SavePages(DataDir)', "SavePages(DemoOutFile('', ''))")
    $t = $t.Replace('DemoEnsureDir(DataDir);', '')

    if ($t -ne $before) {
      $changed++; $touched.Add($f.Name)
      if (-not $DryRun) { Write-Source $f.FullName $t $src.Bom }
    }

    foreach ($line in ($t -split "`n")) {
      if ($line -match "'V:\\" -or $line -match '\.\.\\\.\.\\RealSamples' -or $line -match 'TPath\.Combine\(DataDir') {
        $left.Add(('{0,-30} {1}  {2}' -f $dir.Name, $f.Name, $line.Trim()))
      }
    }
  }

  if ($touched.Count -gt 0) { $report.Add(('{0,-30} {1}' -f $dir.Name, ($touched -join ', '))) }
}

$logDir = Join-Path $Root 'Temp'
if (-not (Test-Path -LiteralPath $logDir)) { New-Item -ItemType Directory -Path $logDir | Out-Null }
$name = if ($DryRun) { 'flatphoto_dryrun.txt' } else { 'flatphoto_apply.txt' }
($report -join $nl) | Set-Content -LiteralPath (Join-Path $logDir $name) -Encoding UTF8
($left   -join $nl) | Set-Content -LiteralPath (Join-Path $logDir ($name -replace '\.txt$', '_left.txt')) -Encoding UTF8

Write-Output ("files ahead : {0}" -f $changed)
Write-Output ("mode        : {0}" -f $(if ($DryRun) { 'dry run' } else { 'applied' }))
Write-Output ("leftovers   : {0}" -f $left.Count)
$left | Select-Object -First 15 | ForEach-Object { Write-Output $_ }
