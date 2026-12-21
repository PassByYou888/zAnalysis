<#
  NormalizeEol.ps1 - every source file in the suite uses CR+LF, one BOM state.

  The tree arrived with three habits (pure CRLF, pure LF, and files my own edits
  made mixed), which makes diffs unreadable and breaks the house rule.  This
  rewrites only the line terminators and keeps each file's BOM decision.

  Usage: powershell -ExecutionPolicy Bypass -File Common\NormalizeEol.ps1 [-DryRun]
#>
[CmdletBinding()]
param(
  [string] $Root = 'S:\Industry_Demo',
  [switch] $DryRun
)

$ErrorActionPreference = 'Stop'
$fixed = 0
$detail = New-Object System.Collections.Generic.List[string]

$files = Get-ChildItem -LiteralPath $Root -Recurse -File -Include *.pas, *.dpr, *.dfm, *.fmx |
         Where-Object { $_.FullName -notmatch '\\Temp\\' -and $_.FullName -notmatch '\\Binary\\' }

foreach ($f in $files) {
  $bytes = [System.IO.File]::ReadAllBytes($f.FullName)
  $bom = ($bytes.Length -ge 3 -and $bytes[0] -eq 0xEF -and $bytes[1] -eq 0xBB -and $bytes[2] -eq 0xBF)
  $text = [System.Text.Encoding]::UTF8.GetString($bytes)
  if ($bom) { $text = $text.Substring(1) }

  # One CR at most in front of every LF: the tree also picked up CR CR LF
  # pairs from an earlier rewrite, and a stray CR shows up as a broken glyph
  # in some editors.
  $norm = [regex]::Replace($text, "\r+\n", "`r`n")
  $norm = $norm.Replace("`r`n", "`n").Replace("`n", "`r`n")
  if ($norm -ne $text) {
    $fixed++
    $detail.Add($f.FullName.Substring($Root.Length + 1))
    if (-not $DryRun) {
      [System.IO.File]::WriteAllText($f.FullName, $norm, (New-Object System.Text.UTF8Encoding($bom)))
    }
  }
}

$detail | Set-Content -LiteralPath (Join-Path $Root ('Temp\eol_' + $(if ($DryRun) { 'dryrun' } else { 'apply' }) + '.txt')) -Encoding UTF8
Write-Output ("scanned : {0}" -f $files.Count)
Write-Output ("to fix  : {0} ({1})" -f $fixed, $(if ($DryRun) { 'dry run' } else { 'applied' }))
