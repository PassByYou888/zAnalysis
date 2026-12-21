# run_exe.ps1 - run one demo executable with a hard timeout and report the exit
# code.  GUI subsystem programs do not block the caller in PowerShell and
# Start-Process -Wait has proven unreliable on this share, so the wait is done
# on the process object and a timeout kills the child instead of hanging the
# whole session.
#
# Usage: run_exe.ps1 -Exe <path> [-Args <string[]>] [-TimeoutSec 90]

param(
    [Parameter(Mandatory = $true)][string]$Exe,
    [string[]]$Arguments = @(),
    [int]$TimeoutSec = 90
)

$ErrorActionPreference = 'Stop'
$full = (Resolve-Path -LiteralPath $Exe).Path
$psi = New-Object System.Diagnostics.ProcessStartInfo
$psi.FileName = $full
$psi.WorkingDirectory = [System.IO.Path]::GetDirectoryName($full)
$psi.UseShellExecute = $false
$psi.RedirectStandardOutput = $true
$psi.RedirectStandardError = $true
foreach ($a in $Arguments) { $psi.ArgumentList.Add($a) }

$p = [System.Diagnostics.Process]::Start($psi)
if (-not $p.WaitForExit($TimeoutSec * 1000)) {
    Write-Output "TIMEOUT after ${TimeoutSec}s - killing"
    try { $p.Kill($true) } catch { }
    $p.WaitForExit(5000) | Out-Null
    Write-Output "exit=TIMEOUT"
    exit 99
}
$out = $p.StandardOutput.ReadToEnd()
$err = $p.StandardError.ReadToEnd()
if ($out) { Write-Output $out.TrimEnd() }
if ($err) { Write-Output "STDERR: $($err.TrimEnd())" }
Write-Output "exit=$($p.ExitCode)"
exit $p.ExitCode
