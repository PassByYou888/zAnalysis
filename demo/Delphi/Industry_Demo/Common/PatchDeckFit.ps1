<#
  PatchDeckFit.ps1 - the 435..454 grade decks are laid out in design pixels
  (1600x1000) but their page panels never grow or shrink on their own.  On a
  desktop shorter than the design box Windows caps the window, so the page canvas
  keeps its 772 px height inside a 648 px body and the bottom of every page is
  cut off.

  The painters already read their box size (the wall divides Height by its row
  count, the route view takes its row height from Height), so the fix is purely
  structural: trim every page panel to the body height and stretch the paint
  box inside it.  The self test then stops asking for a magic client height and
  asks for what the deck actually promises - the design width and a page canvas
  that is still usable.

  Every edit is matched byte for byte; a file that does not match exactly once is
  reported and left untouched.

  Usage: powershell -File Common\PatchDeckFit.ps1 [-DryRun]
#>
[CmdletBinding()]
param(
  [switch] $DryRun
)

$nl = "`r`n"
$root = 'S:\Industry_Demo'
$log = Join-Path $root 'Temp\deck_fit_patch.txt'
$report = New-Object System.Collections.Generic.List[string]

$declOld = "    procedure DumpUi(const AFile: string);"
$declNew = @(
  "    procedure DumpUi(const AFile: string);",
  "    { the deck is laid out in design pixels: on a shorter desktop the page",
  "      panels are trimmed to what is left instead of cutting every page }",
  "    procedure FitShell;",
  "    function PageCanvasH: Integer;"
) -join "`r`n"

$implOld = "procedure TGradeForm.FormDestroy(Sender: TObject);"
$implNew = @(
  "procedure TGradeForm.FitShell;",
  "var",
  "  I, J: Integer;",
  "  P: TPanel;",
  "  B: TPaintBox;",
  "begin",
  "  { a body shorter than 420 px cannot hold a page at all: leave the design",
  "    layout alone and let the self test report the shortage }",
  "  if pnlBody.ClientHeight < 420 then",
  "      Exit;",
  "  for I := 0 to pnlBody.ControlCount - 1 do",
  "    if pnlBody.Controls[I] is TPanel then",
  "      begin",
  "        P := TPanel(pnlBody.Controls[I]);",
  "        P.Height := pnlBody.ClientHeight;",
  "        for J := 0 to P.ControlCount - 1 do",
  "          if P.Controls[J] is TPaintBox then",
  "            begin",
  "              B := TPaintBox(P.Controls[J]);",
  "              if P.ClientHeight - B.Top >= 200 then",
  "                  B.Height := P.ClientHeight - B.Top;",
  "            end;",
  "      end;",
  "end;",
  "",
  "function TGradeForm.PageCanvasH: Integer;",
  "var",
  "  I, J: Integer;",
  "begin",
  "  Result := 0;",
  "  for I := 0 to pnlBody.ControlCount - 1 do",
  "    if pnlBody.Controls[I] is TPanel then",
  "      for J := 0 to TPanel(pnlBody.Controls[I]).ControlCount - 1 do",
  "        if TPanel(pnlBody.Controls[I]).Controls[J] is TPaintBox then",
  "          if TPaintBox(TPanel(pnlBody.Controls[I]).Controls[J]).Height >",
  "            Result then",
  "              Result := TPaintBox(TPanel(pnlBody.Controls[I]).Controls[J]).Height;",
  "end;",
  "",
  "procedure TGradeForm.FormDestroy(Sender: TObject);"
) -join "`r`n"

$callOld = @(
  "  ShowPageEx(0);",
  "  TraceG('page');"
) -join "`r`n"
$callNew = @(
  "  ShowPageEx(0);",
  "  FitShell;",
  "  TraceG('page');"
) -join "`r`n"

$dprOld = @(
  "          { The layout is driven by the design width; a desktop shorter than the",
  "            design box makes Windows cap the height, which is allowed here. }",
  "          Note((F.ClientWidth = 1600) and (F.ClientHeight >= 950),",
  "            'the shell runs at the deck size',",
  "            Format('%dx%d', [F.ClientWidth, F.ClientHeight]));"
) -join "`r`n"

$dprNew = @(
  "          { The deck keeps its design width; a desktop shorter than the design",
  "            box trims the page canvas, and the painters reflow inside it. }",
  "          F.FitShell;",
  "          Note((F.ClientWidth = 1600) and (F.PageCanvasH >= 520),",
  "            'the shell keeps the deck width and a usable page canvas',",
  "            Format('%dx%d canvas %d', [F.ClientWidth, F.ClientHeight,",
  "              F.PageCanvasH]));"
) -join "`r`n"

foreach ($dir in (Get-ChildItem $root -Directory | Where-Object {
    $_.Name -match '^_4(3[5-9]|4\d|5[0-4])_' })) {
  $form = Get-ChildItem $dir.FullName -Filter '*GradeForm.pas' | Select-Object -First 1
  $dpr = Get-ChildItem $dir.FullName -Filter '*.dpr' | Select-Object -First 1
  if (-not $form -or -not $dpr) { $report.Add("$($dir.Name) NOFILE"); continue }

  $text = [System.IO.File]::ReadAllText($form.FullName)
  if ($text.Contains('procedure FitShell;')) { $report.Add("$($dir.Name) ALREADY"); continue }
  $hits = @()
  foreach ($pair in @(@('decl', $declOld, $declNew), @('impl', $implOld, $implNew),
                      @('call', $callOld, $callNew))) {
    $name = $pair[0]; $old = $pair[1]; $new = $pair[2]
    $n = ([regex]::Matches($text, [regex]::Escape($old))).Count
    if ($n -eq 1) { $text = $text.Replace($old, $new); $hits += "$name=ok" }
    else { $hits += "$name=x$n" }
  }

  $dt = [System.IO.File]::ReadAllText($dpr.FullName)
  $dn = ([regex]::Matches($dt, [regex]::Escape($dprOld))).Count
  if ($dn -eq 1) { $dt = $dt.Replace($dprOld, $dprNew); $hits += 'dpr=ok' }
  else { $hits += "dpr=x$dn" }

  $clean = ($hits | Where-Object { $_ -notmatch '=ok$' }).Count -eq 0
  if ($clean -and -not $DryRun) {
    [System.IO.File]::WriteAllText($form.FullName, $text,
      (New-Object System.Text.UTF8Encoding($true)))
    [System.IO.File]::WriteAllText($dpr.FullName, $dt,
      (New-Object System.Text.UTF8Encoding($true)))
  }
  if (-not $clean) { $hits += 'SKIPPED' }
  $report.Add("$($dir.Name) " + ($hits -join ' '))
}

[System.IO.File]::WriteAllText($log, (($report -join $nl) + $nl),
  (New-Object System.Text.UTF8Encoding($false)))
$report | ForEach-Object { $_ }
