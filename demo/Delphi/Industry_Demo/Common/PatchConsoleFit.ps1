<#
  PatchConsoleFit.ps1 - the 469..471 inspection consoles are laid out at a
  strict 1360x900 design box and their self test asserted that exact client
  height.  On a 1798x895 desktop Windows caps the window at 876, so the check
  failed even though every page still fits inside the shorter body panel.

  The check was measuring the desktop, not the deck.  These three get a public
  PageFits that walks the page panels and asks the only question that matters:
  does the deepest fixed control still sit inside the body the form actually
  got?  The self test then asserts the design width plus that fit.

  Every edit is matched byte for byte and reported; a file that does not match
  exactly once is left untouched.

  Usage: powershell -File Common\PatchConsoleFit.ps1 [-DryRun]
#>
[CmdletBinding()]
param(
  [switch] $DryRun
)

$nl = "`r`n"
$root = 'S:\Industry_Demo'
$log = Join-Path $root 'Temp\console_fit_patch.txt'
$report = New-Object System.Collections.Generic.List[string]

$jobs = @(
  @{ Dir = '_469_PrintRegister'; Form = '_469_PrintRegForm.pas'; Dpr = '_469_PrintRegister.dpr'
     Cls = 'TRegForm'; Anchor = '    procedure Boot;'; Ind = '    ' },
  @{ Dir = '_470_CableSag'; Form = '_470_CableSagForm.pas'; Dpr = '_470_CableSag.dpr'
     Cls = 'TCableForm'; Anchor = '    function SaveWindow(const AFile: string): Boolean;'; Ind = '      ' },
  @{ Dir = '_471_TorqueAudit'; Form = '_471_TorqueAuditForm.pas'; Dpr = '_471_TorqueAudit.dpr'
     Cls = 'TAuditForm'; Anchor = '    procedure ShowPage(const AIndex: Integer);'; Ind = '      ' }
)

foreach ($j in $jobs) {
  $formPath = Join-Path (Join-Path $root $j.Dir) $j.Form
  $dprPath = Join-Path (Join-Path $root $j.Dir) $j.Dpr
  $text = [System.IO.File]::ReadAllText($formPath)
  if ($text.Contains('function PageFits: Boolean;')) { $report.Add("$($j.Dir) ALREADY"); continue }

  $hits = @()

  $declOld = $j.Anchor
  $declNew = @(
    "    { the deck is laid out at 1360x900; a shorter desktop only trims the",
    "      body panel, so the pages are checked against the body they got }",
    "    function PageFits: Boolean;",
    $j.Anchor
  ) -join $nl

  $implOld = "procedure $($j.Cls).FormCreate(Sender: TObject);"
  $implNew = @(
    "function $($j.Cls).PageFits: Boolean;",
    "var",
    "  I, J: Integer;",
    "  P: TPanel;",
    "begin",
    "  Result := pnlBody.ClientHeight > 0;",
    "  if not Result then",
    "      Exit;",
    "  for I := 0 to pnlBody.ControlCount - 1 do",
    "    if pnlBody.Controls[I] is TPanel then",
    "      begin",
    "        P := TPanel(pnlBody.Controls[I]);",
    "        for J := 0 to P.ControlCount - 1 do",
    "          if (P.Controls[J].Top + P.Controls[J].Height) >",
    "            pnlBody.ClientHeight then",
    "              Result := False;",
    "      end;",
    "end;",
    "",
    "procedure $($j.Cls).FormCreate(Sender: TObject);"
  ) -join $nl

  foreach ($pair in @(@('decl', $declOld, $declNew), @('impl', $implOld, $implNew))) {
    $n = ([regex]::Matches($text, [regex]::Escape($pair[1]))).Count
    if ($n -eq 1) { $text = $text.Replace($pair[1], $pair[2]); $hits += "$($pair[0])=ok" }
    else { $hits += "$($pair[0])=x$n" }
  }

  $dprOld = @(
    "$($j.Ind)Check('size', (GForm.ClientWidth = 1360) and (GForm.ClientHeight = 900),",
    "$($j.Ind)  Format('%dx%d', [GForm.ClientWidth, GForm.ClientHeight]));"
  ) -join $nl
  $dprNew = @(
    "$($j.Ind)Check('size', (GForm.ClientWidth = 1360) and GForm.PageFits,",
    "$($j.Ind)  Format('%dx%d body %d', [GForm.ClientWidth, GForm.ClientHeight,",
    "$($j.Ind)    GForm.pnlBody.ClientHeight]));"
  ) -join $nl

  $dt = [System.IO.File]::ReadAllText($dprPath)
  $dn = ([regex]::Matches($dt, [regex]::Escape($dprOld))).Count
  if ($dn -eq 1) { $dt = $dt.Replace($dprOld, $dprNew); $hits += 'dpr=ok' }
  else { $hits += "dpr=x$dn" }

  $clean = ($hits | Where-Object { $_ -notmatch '=ok$' }).Count -eq 0
  if ($clean -and -not $DryRun) {
    [System.IO.File]::WriteAllText($formPath, $text, (New-Object System.Text.UTF8Encoding($true)))
    [System.IO.File]::WriteAllText($dprPath, $dt, (New-Object System.Text.UTF8Encoding($true)))
  }
  if (-not $clean) { $hits += 'SKIPPED' }
  $report.Add("$($j.Dir) " + ($hits -join ' '))
}

[System.IO.File]::WriteAllText($log, (($report -join $nl) + $nl),
  (New-Object System.Text.UTF8Encoding($false)))
$report | ForEach-Object { $_ }
