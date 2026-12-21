# ink_probe.ps1 - measure whether regions of a PNG actually carry content.
# The owner's rule is "check the screenshot with eyes".  This script is the
# machine half of that check: it cannot judge taste, but it can prove that a
# label is not empty, that a panel boundary really exists, and that a plot
# contains more than one colour - the three things that go wrong silently.
#
# Usage:
#   ink_probe.ps1 -Image <png> -Regions "title:16:10:560:32:400,plot:12:188:776:528:150"
#   ink_probe.ps1 -Image <png> -Points "gap:297:120,panel:800:200"
#   ink_probe.ps1 -Image <png> -Colors "plot:12:188:776:528"
#
# Region fields: name:x:y:w:h:threshold   (ink = pixels darker than threshold)
# Point fields : name:x:y                 (prints R,G,B)
# Colors field : name:x:y:w:h             (prints distinct colours, sampled)

param(
    [Parameter(Mandatory = $true)][string]$Image,
    [string[]]$Regions = @(),
    [string[]]$Points = @(),
    [string[]]$Colors = @()
)

Add-Type -AssemblyName System.Drawing
$bmp = New-Object System.Drawing.Bitmap ((Resolve-Path -LiteralPath $Image).Path)
Write-Output "image=$($bmp.Width)x$($bmp.Height)"

foreach ($spec in $Regions) {
    $f = $spec.Split(':')
    $name = $f[0]; $x = [int]$f[1]; $y = [int]$f[2]; $w = [int]$f[3]; $h = [int]$f[4]; $thr = [int]$f[5]
    $ink = 0
    $maxX = [Math]::Min($bmp.Width, $x + $w); $maxY = [Math]::Min($bmp.Height, $y + $h)
    for ($yy = [Math]::Max(0, $y); $yy -lt $maxY; $yy++) {
        for ($xx = [Math]::Max(0, $x); $xx -lt $maxX; $xx++) {
            $c = $bmp.GetPixel($xx, $yy)
            if (($c.R + $c.G + $c.B) -lt $thr) { $ink++ }
        }
    }
    Write-Output "$name.ink=$ink"
}

foreach ($spec in $Points) {
    $f = $spec.Split(':')
    $c = $bmp.GetPixel([int]$f[1], [int]$f[2])
    Write-Output "$($f[0])=$($c.R),$($c.G),$($c.B)"
}

foreach ($spec in $Colors) {
    $f = $spec.Split(':')
    $name = $f[0]; $x = [int]$f[1]; $y = [int]$f[2]; $w = [int]$f[3]; $h = [int]$f[4]
    $set = New-Object 'System.Collections.Generic.HashSet[int]'
    $maxX = [Math]::Min($bmp.Width, $x + $w); $maxY = [Math]::Min($bmp.Height, $y + $h)
    for ($yy = [Math]::Max(0, $y); $yy -lt $maxY; $yy += 2) {
        for ($xx = [Math]::Max(0, $x); $xx -lt $maxX; $xx += 2) {
            $c = $bmp.GetPixel($xx, $yy)
            [void]$set.Add(($c.R -shl 16) -bor ($c.G -shl 8) -bor $c.B)
        }
    }
    Write-Output "$name.colors=$($set.Count)"
}

$bmp.Dispose()
