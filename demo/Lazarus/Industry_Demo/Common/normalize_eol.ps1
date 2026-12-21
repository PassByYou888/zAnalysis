# normalize_eol.ps1 - force CR+LF line endings, no BOM, UTF-8.
# The owner's rule 12: every source, form and note file in a port uses CR+LF.
# Written as a script because doing it by hand leaves one file behind, and a
# mixed tree makes diffs against the Delphi original unreadable.
#
# Usage: normalize_eol.ps1 -Path Q:\Industry_Demo\_297_Industry_SpcControl

param(
    [Parameter(Mandatory = $true)][string]$Path,
    [string[]]$Include = @('*.pas', '*.lpr', '*.lpi', '*.lfm', '*.ps1', '*.md', '*.lpk')
)

$utf8 = New-Object System.Text.UTF8Encoding($false)
$changed = 0
foreach ($pattern in $Include) {
    Get-ChildItem -LiteralPath $Path -Filter $pattern -File -Recurse -ErrorAction SilentlyContinue | ForEach-Object {
        $file = $_.FullName
        $text = [System.IO.File]::ReadAllText($file)
        $norm = $text -replace "`r`n", "`n"
        $norm = $norm -replace "`n", "`r`n"
        $before = [System.IO.File]::ReadAllBytes($file)
        $after = $utf8.GetBytes($norm)
        $same = ($before.Length -eq $after.Length)
        if ($same) {
            for ($i = 0; $i -lt $before.Length; $i++) { if ($before[$i] -ne $after[$i]) { $same = $false; break } }
        }
        if (-not $same) {
            [System.IO.File]::WriteAllText($file, $norm, $utf8)
            $changed++
            Write-Output "normalized $($_.Name)"
        }
    }
}
Write-Output "files changed: $changed"
