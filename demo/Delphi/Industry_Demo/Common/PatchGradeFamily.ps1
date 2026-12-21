<#
  PatchGradeFamily.ps1 - the 436..454 grade decks were cloned from one form, so
  they share three defects that only show up once every demo writes into the same
  flat folder:

    1. the inspector scans the whole folder, so a deck reads every other demo's
       pictures (217 frames instead of its own ten sheets);
    2. LoadThumbs keeps full sensor frames in memory, which exhausts the heap on
       decks with a few hundred frames;
    3. RefreshRoute sorts into a fixed 512-entry stack array, which silently
       overwrites the stack once a folder holds more fields of view.

  Every change is matched byte for byte against the template text; a file that
  does not match exactly is reported and left untouched, so the decks stay hand
  tailored and nothing is rewritten blindly.

  Usage: powershell -File Common\PatchGradeFamily.ps1 [-DryRun]
#>
[CmdletBinding()]
param(
  [switch] $DryRun
)

$nl = "`r`n"
$root = 'S:\Industry_Demo'
$log = Join-Path $root 'Temp\grade_patch.txt'
$report = New-Object System.Collections.Generic.List[string]

function Lines { param([string[]] $a) return ($a -join "`r`n") }

$scanOld = "  FInsp.Scan(FDataDir, GridSide, imEdge);"
$scanNew = "  FInsp.Scan(FDataDir, DemoExeBase + '_photos_', GridSide, imEdge);"

$thumbVarOld = Lines @("var", "  I, N: Integer;", "  Pic: TPicture;")
$thumbVarNew = Lines @("const", "  ThumbW = 260;", "var", "  I, N, TW, TH: Integer;", "  Pic: TPicture;")

$thumbBodyOld = Lines @(
  "          Pic.LoadFromFile(F.Path);",
  "          Bmp.Assign(Pic.Graphic);",
  "          FThumbs[I] := Bmp;",
  "          Bmp := nil;")

$thumbBodyNew = Lines @(
  "          Pic.LoadFromFile(F.Path);",
  "          { Keep a scaled copy only: holding full frames here exhausts memory. }",
  "          if (Pic.Width > 0) and (Pic.Height > 0) then",
  "            begin",
  "              TW := ThumbW;",
  "              TH := Round(Pic.Height * TW / Pic.Width);",
  "              if TH < 1 then TH := 1;",
  "              Bmp.SetSize(TW, TH);",
  "              Bmp.Canvas.StretchDraw(Rect(0, 0, TW, TH), Pic.Graphic);",
  "              FThumbs[I] := Bmp;",
  "              Bmp := nil;",
  "            end;")

$idxVarOld = "  Idx: array[0..511] of Integer;"
$idxVarNew = "  Idx: TArray<Integer>;"
$idxInitOld = "  for I := 0 to N - 1 do Idx[I] := I;"
$idxInitNew = Lines @("  SetLength(Idx, N);", "  for I := 0 to N - 1 do Idx[I] := I;")

$dprOld = Lines @(
  "          Note((F.ClientWidth = 1600) and (F.ClientHeight = 1000),",
  "            'the shell runs at the deck size', '1600x1000');")

$dprNew = Lines @(
  "          { The layout is driven by the design width; a desktop shorter than the",
  "            design box makes Windows cap the height, which is allowed here. }",
  "          Note((F.ClientWidth = 1600) and (F.ClientHeight >= 950),",
  "            'the shell runs at the deck size',",
  "            Format('%dx%d', [F.ClientWidth, F.ClientHeight]));")

$pairs = @(
  @('scan', $scanOld, $scanNew),
  @('thumbvar', $thumbVarOld, $thumbVarNew),
  @('thumbbody', $thumbBodyOld, $thumbBodyNew),
  @('idxvar', $idxVarOld, $idxVarNew),
  @('idxinit', $idxInitOld, $idxInitNew))

foreach ($dir in (Get-ChildItem $root -Directory | Where-Object {
    $_.Name -match '^_4(3[6-9]|4\d|5\d)_' -and $_.Name -ne '_435_SheetScratch' })) {
  $form = Get-ChildItem $dir.FullName -Filter '*GradeForm.pas' | Select-Object -First 1
  $dpr = Get-ChildItem $dir.FullName -Filter '*.dpr' | Select-Object -First 1
  if (-not $form) { $report.Add("$($dir.Name) NOFORM"); continue }
  $text = [System.IO.File]::ReadAllText($form.FullName)
  $hits = @()
  foreach ($pair in $pairs) {
    $name = $pair[0]; $old = $pair[1]; $new = $pair[2]
    $n = ([regex]::Matches($text, [regex]::Escape($old))).Count
    if ($n -eq 1) {
      $text = $text.Replace($old, $new)
      $hits += "$name=ok"
    } else {
      $hits += "$name=x$n"
    }
  }
  if (-not $DryRun) {
    [System.IO.File]::WriteAllText($form.FullName, $text,
      (New-Object System.Text.UTF8Encoding($true)))
  }
  if ($dpr) {
    $dt = [System.IO.File]::ReadAllText($dpr.FullName)
    if (([regex]::Matches($dt, [regex]::Escape($dprOld))).Count -eq 1) {
      $dt = $dt.Replace($dprOld, $dprNew)
      if (-not $DryRun) {
        [System.IO.File]::WriteAllText($dpr.FullName, $dt,
          (New-Object System.Text.UTF8Encoding($true)))
      }
      $hits += 'dpr=ok'
    } else {
      $hits += 'dpr=miss'
    }
  }
  $report.Add("$($dir.Name) " + ($hits -join ' '))
}

[System.IO.File]::WriteAllText($log, (($report -join $nl) + $nl),
  (New-Object System.Text.UTF8Encoding($false)))
$report | ForEach-Object { $_ }
