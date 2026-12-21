# image_diff.ps1 - numeric comparison of two PNG/JPG files of the same size.
# Built for the industry port: the Delphi build left a preview.png per demo, and
# "looks the same" is not evidence.  Prints size, mean absolute channel
# difference, and the share of pixels that differ strongly, which is what
# separates "same layout, different antialiasing" from "wrong layout".
#
# Usage: image_diff.ps1 -A <delphi.png> -B <port.png> [-Strong 48]

param(
    [Parameter(Mandatory = $true)][string]$A,
    [Parameter(Mandatory = $true)][string]$B,
    [int]$Strong = 48
)

Add-Type -AssemblyName System.Drawing

$ia = [System.Drawing.Bitmap]::FromFile((Resolve-Path -LiteralPath $A))
$ib = [System.Drawing.Bitmap]::FromFile((Resolve-Path -LiteralPath $B))
try {
    Write-Output ("A={0} {1}x{2}" -f (Split-Path $A -Leaf), $ia.Width, $ia.Height)
    Write-Output ("B={0} {1}x{2}" -f (Split-Path $B -Leaf), $ib.Width, $ib.Height)
    if ($ia.Width -ne $ib.Width -or $ia.Height -ne $ib.Height) {
        Write-Output 'size-mismatch: comparison stopped'
        return
    }
    $sum = 0.0
    $strong = 0
    $step = 2
    $count = 0
    for ($y = 0; $y -lt $ia.Height; $y += $step) {
        for ($x = 0; $x -lt $ia.Width; $x += $step) {
            $pa = $ia.GetPixel($x, $y)
            $pb = $ib.GetPixel($x, $y)
            $d = [Math]::Abs($pa.R - $pb.R) + [Math]::Abs($pa.G - $pb.G) + [Math]::Abs($pa.B - $pb.B)
            $sum += $d
            if ($d -ge $Strong) { $strong++ }
            $count++
        }
    }
    Write-Output ("sampled={0}" -f $count)
    Write-Output ("meanAbsDiff={0:N2} (0-765)" -f ($sum / $count))
    Write-Output ("strongDiffRatio={0:P2}" -f ($strong / $count))
}
finally {
    $ia.Dispose()
    $ib.Dispose()
}
