<#
  RunOne.ps1 - run a single demo with arguments, capture console text and exit
  code into Temp\runone.txt.  Used when a demo leaves no output at all and the
  reason has to be read from its own stdout.

  Usage: powershell -File Common\RunOne.ps1 -Exe <path> [-Arguments '--selftest']
#>
[CmdletBinding()]
param(
  [Parameter(Mandatory = $true)][string] $Exe,
  [string] $Arguments = '--selftest',
  [string] $Out = 'S:\Industry_Demo\Temp\runone.txt',
  [int] $Wait = 30
)

$ErrorActionPreference = 'Continue'
$ErrorActionPreference = 'Continue'
$info = New-Object System.Diagnostics.ProcessStartInfo
$info.FileName = $Exe
$info.Arguments = $Arguments
$info.UseShellExecute = $false
$info.RedirectStandardOutput = $true
$info.RedirectStandardError = $true
$info.WorkingDirectory = [System.IO.Path]::GetDirectoryName($Exe)

$p = [System.Diagnostics.Process]::Start($info)
$stdout = $p.StandardOutput.ReadToEndAsync()
$stderr = $p.StandardError.ReadToEndAsync()
if (-not $p.WaitForExit($Wait * 1000)) {
  try { $p.Kill() } catch { }
  $note = 'TIMEOUT'
} else {
  $note = 'exit=' + $p.ExitCode
}
$text = "$Exe $Arguments`r`n[$note]`r`n--- stdout ---`r`n" + $stdout.Result +
        "`r`n--- stderr ---`r`n" + $stderr.Result
[System.IO.File]::WriteAllText($Out, $text, (New-Object System.Text.UTF8Encoding($false)))
