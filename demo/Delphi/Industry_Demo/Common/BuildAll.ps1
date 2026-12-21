<#
  BuildAll.ps1 - rebuild the industry demo suite (297..465) with the Delphi
  compiler that ships with RAD Studio.

  Every project inherits "..\Common" from its own .dproj and takes the Z
  source roots from the DCC_UnitSearchPath environment variable, which this
  script fills in.  Nothing here stores an absolute project path: the suite
  root is derived from the folder that holds this script, so the whole tree can
  be copied to another drive and still build.

  Usage (from anywhere):
    powershell -ExecutionPolicy Bypass -File Common\BuildAll.ps1
    powershell -ExecutionPolicy Bypass -File Common\BuildAll.ps1 -Only _297_Industry_SpcControl
    powershell -ExecutionPolicy Bypass -File Common\BuildAll.ps1 -Filter '^_3'
    powershell -ExecutionPolicy Bypass -File Common\BuildAll.ps1 -Platform Win64

  Output:
    executables -> ..\Binary
    dcu/temp    -> ..\Temp\dcu\$(MSBuildProjectName)\$(Platform)\$(Config)
    build logs  -> ..\Temp\build_logs
#>
[CmdletBinding()]
param(
    [string]$BdsRoot = '',

    # Suite root: the parent of this script's folder.  Relative by design.
    [string]$SuiteRoot = '',

    [string]$ZRoot = 'X:\',
    [string]$Config = 'Release',
    [string]$Platform = 'Win32',
    [string]$Filter = '',
    [string[]]$Only = @()
)

$ErrorActionPreference = 'Stop'

if (-not $SuiteRoot) {
    $SuiteRoot = Split-Path -Parent $PSScriptRoot
}
$SuiteRoot = (Resolve-Path -LiteralPath $SuiteRoot).Path

function Resolve-BdsRoot {
    param([string]$Requested)
    if ($Requested) {
        if (-not (Test-Path -LiteralPath $Requested)) {
            throw "Delphi root not found: $Requested"
        }
        return $Requested
    }
    $candidates = Get-ChildItem 'C:\Program Files (x86)\Embarcadero\Studio' -Directory -ErrorAction SilentlyContinue |
        Sort-Object Name -Descending
    if (-not $candidates) {
        throw 'No Embarcadero Studio installation found; pass -BdsRoot explicitly.'
    }
    return $candidates[0].FullName
}

$bds = Resolve-BdsRoot -Requested $BdsRoot
Write-Host "Delphi root : $bds"
Write-Host "Suite root  : $SuiteRoot"

$env:BDS = $bds
$env:BDSINCLUDE = (@(
        (Join-Path $bds 'include'),
        (Join-Path $bds 'include\windows\rtl'),
        (Join-Path $bds 'include\windows\fmx'),
        (Join-Path $bds 'include\windows\vcl'),
        (Join-Path $bds 'include\windows\db')
    ) -join ';')
$env:Path = (Join-Path $bds 'bin') + ';' + (Join-Path $bds 'bin64') + ';' + $env:Path

# The Z sources are split across several folders; dcc needs all of them.
$env:DCC_UnitSearchPath = (@(
        $ZRoot,
        (Join-Path $ZRoot 'Render'),
        (Join-Path $ZRoot 'Render\DrawInterfaceInFMX'),
        (Join-Path $ZRoot 'h264'),
        (Join-Path $ZRoot 'h265'),
        (Join-Path $ZRoot 'Learn'),
        (Join-Path $ZRoot 'Chinese'),
        (Join-Path $ZRoot 'server'),
        (Join-Path $ZRoot 'ScriptEngine')
    ) -join ';')
Write-Host "Unit path   : $env:DCC_UnitSearchPath"

$msbuild = Join-Path $env:WINDIR 'Microsoft.NET\Framework64\v4.0.30319\MSBuild.exe'
if (-not (Test-Path -LiteralPath $msbuild)) {
    throw "MSBuild.exe not found: $msbuild"
}

$logDir = Join-Path (Join-Path $SuiteRoot 'Temp') 'build_logs'
New-Item -ItemType Directory -Force -Path $logDir | Out-Null

$projects = @()
if ($Only.Count -gt 0) {
    foreach ($name in $Only) {
        $dproj = Join-Path (Join-Path $SuiteRoot $name) "$name.dproj"
        if (-not (Test-Path -LiteralPath $dproj)) {
            throw "Project not found: $dproj"
        }
        $projects += Get-Item -LiteralPath $dproj
    }
} elseif ($Filter) {
    $projects += Get-ChildItem -LiteralPath $SuiteRoot -Directory |
        Where-Object { $_.Name -match $Filter } |
        ForEach-Object { Get-ChildItem -LiteralPath $_.FullName -Filter '*.dproj' -File } |
        Sort-Object FullName
} else {
    $projects += Get-ChildItem -LiteralPath $SuiteRoot -Directory |
        Where-Object { $_.Name -match '^_' } |
        ForEach-Object { Get-ChildItem -LiteralPath $_.FullName -Filter '*.dproj' -File } |
        Sort-Object FullName
}

if (-not $projects) {
    throw "No .dproj selected (filter '$Filter', suite root $SuiteRoot)"
}

$results = @()
foreach ($p in $projects) {
    $name = $p.BaseName
    $log = Join-Path $logDir ($name + '.log')
    $sw = [System.Diagnostics.Stopwatch]::StartNew()
    Push-Location -LiteralPath $p.DirectoryName
    try {
        $output = & $msbuild $p.Name '/t:Build' "/p:Config=$Config" "/p:Platform=$Platform" '/nologo' '/v:minimal' 2>&1
        $code = $LASTEXITCODE
    } finally {
        Pop-Location
        $sw.Stop()
    }
    $text = ($output | Out-String)
    Set-Content -LiteralPath $log -Value $text -Encoding UTF8
    $errors = @($output | Select-String -Pattern ': error ' -SimpleMatch)
    $warns = @($output | Select-String -Pattern ': warning ' -SimpleMatch)
    if ($code -eq 0) {
        $state = 'OK'
    } else {
        $state = 'FAIL'
    }
    $results += [pscustomobject]@{
        Project = $name
        State   = $state
        Seconds = [math]::Round($sw.Elapsed.TotalSeconds, 1)
        Errors  = $errors.Count
        Warns   = $warns.Count
        First   = if ($errors.Count -gt 0) { $errors[0].Line.Trim() } else { '' }
    }
    Write-Host ("{0,-34} {1,-4} {2,6:n1}s" -f $name, $state, $sw.Elapsed.TotalSeconds)
}

Write-Host ''
$failed = @($results | Where-Object { $_.State -ne 'OK' })
foreach ($r in $results) {
    if ($r.State -ne 'OK') {
        Write-Host ("{0}: {1}" -f $r.Project, $r.First)
    }
}
Write-Host ("Built {0} project(s), {1} failed. Logs in {2}" -f $results.Count, $failed.Count, $logDir)

if ($failed.Count -gt 0) { exit 1 }
exit 0
