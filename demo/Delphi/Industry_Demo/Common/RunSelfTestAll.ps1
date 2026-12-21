<#
  RunSelfTestAll.ps1 - run every demo's --selftest once, in order, verdict only.

  Each demo is started through `cmd /c start` so this script never holds the
  child's console handle (a waiting parent hangs on this machine), polled by
  process name, then killed if it outstayed its budget.  The verdict is read
  back from <exe>_selftest.txt.

  Meant to be launched detached; it writes its own log as it goes.
#>
[CmdletBinding()]
param(
  [string] $Binary = 'S:\Industry_Demo\Binary',
  [string] $Out    = 'S:\Industry_Demo\Temp\selftest_sweep.txt',
  [int]    $Budget = 25,
  [string] $Filter = '.*'
)

$ErrorActionPreference = 'Stop'
$lines = New-Object System.Collections.Generic.List[string]

$exes = Get-ChildItem -LiteralPath $Binary -File -Filter '*.exe' |
        Where-Object { $_.Name -match '^_\d{3}_' -and $_.Name -match $Filter } |
        Sort-Object Name

"start $($exes.Count) demo(s) at $(Get-Date -Format HH:mm:ss)" | Set-Content -LiteralPath $Out -Encoding UTF8

foreach ($exe in $exes) {
  $base = [System.IO.Path]::GetFileNameWithoutExtension($exe.Name)
  $report = Join-Path $Binary ($base + '_selftest.txt')
  if (Test-Path -LiteralPath $report) { Remove-Item -LiteralPath $report -Force }

  # Start with redirected pipes and drain them asynchronously: a plain
  # WaitForExit on an inherited console handle hangs on this machine.
  $psi = New-Object System.Diagnostics.ProcessStartInfo
  $psi.FileName = $exe.FullName
  $psi.Arguments = '--selftest'
  $psi.UseShellExecute = $false
  $psi.RedirectStandardOutput = $true
  $psi.RedirectStandardError = $true
  $psi.WorkingDirectory = [System.IO.Path]::GetDirectoryName($exe.FullName)
  $note = ''
  try {
    $proc = [System.Diagnostics.Process]::Start($psi)
    $null = $proc.StandardOutput.ReadToEndAsync()
    $null = $proc.StandardError.ReadToEndAsync()
    if (-not $proc.WaitForExit($Budget * 1000)) {
      try { $proc.Kill() } catch { }
      $note = 'killed'
    }
  }
  catch {
    $note = 'start failed: ' + $_.Exception.Message
  }
  Start-Sleep -Milliseconds 300

  $verdict = 'NOFILE'
  if (Test-Path -LiteralPath $report) {
    $txt = Get-Content -LiteralPath $report -Raw -Encoding UTF8
    if ($txt -match 'result=PASS') { $verdict = 'PASS' }
    elseif ($txt -match 'result=FAIL') { $verdict = 'FAIL' }
    elseif ($txt -match 'checks=(\d+) fails=(\d+)') {
      # the inspection-console generation reports checks/fails instead of a flag
      if ([int]$Matches[2] -eq 0) { $verdict = 'PASS' } else { $verdict = 'FAIL' }
    }
    else { $verdict = 'NOFLAG' }
    # some generations print PASS/FAIL lines only; a report with FAIL lines and
    # no flag is a failure, a report with PASS lines and no FAIL line is a pass
    if ($verdict -eq 'NOFLAG') {
      if ($txt -match '(?m)^FAIL') { $verdict = 'FAIL' }
      elseif ($txt -match '(?m)^PASS') { $verdict = 'PASS' }
    }
    if ($txt -match 'client=(\d+x\d+)') { $note = ($note + ' ' + $Matches[1]).Trim() }
  }

  $line = ('{0,-34} {1,-7} {2}' -f $base, $verdict, $note)
  $lines.Add($line)
  Add-Content -LiteralPath $Out -Value $line -Encoding UTF8
}

$pass = ($lines | Where-Object { $_ -match ' PASS ' }).Count
$fail = ($lines | Where-Object { $_ -match ' FAIL ' }).Count
$other = $lines.Count - $pass - $fail
Add-Content -LiteralPath $Out -Value ("total={0} pass={1} fail={2} other={3}" -f $lines.Count, $pass, $fail, $other) -Encoding UTF8
