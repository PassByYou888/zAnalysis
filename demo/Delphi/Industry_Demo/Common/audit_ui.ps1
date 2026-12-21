<#
  audit_ui.ps1 - external UI auditor for the 1400 demo family.

  Why an external tool: the demos are already built and the audit must not
  depend on a demo cooperating (only two of them implement /shot). This script
  drives any VCL window from the outside with plain Win32 calls, so the same
  procedure works for all 90+ executables without touching their sources.

  What it measures, per window size:
    - every child HWND rectangle against the form client rectangle, so a memo
      or a button that hangs past the right/bottom edge is reported as a number
      instead of "looks a bit off";
    - sibling overlap between two windowed controls of the same parent, which
      is how "two labels printed on top of each other" usually starts;
    - a screenshot via PrintWindow, so the same pass also produces the picture
      a human would look at.

  Layout note: everything is derived from the executable path argument; nothing
  about the machine is hard-coded. Output goes to -OutDir only.

  Usage:
    powershell -ExecutionPolicy Bypass -File audit_ui.ps1 -Exe V:\Binary\_1430_JobServer.exe `
        -OutDir V:\_ui_audit\raw -Sizes '1180x860','1024x720','900x640'
#>
[CmdletBinding()]
param(
    [Parameter(Mandatory = $true)][string]$Exe,
    [Parameter(Mandatory = $true)][string]$OutDir,
    [string[]]$Sizes = @('1180x860'),
    [string]$Args = '',
    [int]$SettleMs = 900,
    [int]$StartTimeoutMs = 15000,
    # Buttons whose caption matches this regex are clicked once after the last
    # screenshot. Empty means "inspect only, do not press anything".
    [string]$ClickPattern = '',
    # Press every enabled button once, in the order they appear. Used for the
    # "does any button do nothing, crash, or open a modal" sweep.
    [switch]$ClickAll,
    # Print every descendant rectangle, indented by depth. Only useful when a
    # measurement has to be explained rather than just reported.
    [switch]$DumpRects,
    [switch]$KeepOpen
)

$ErrorActionPreference = 'Stop'

Add-Type -AssemblyName System.Drawing
Add-Type -AssemblyName System.Windows.Forms

if (-not ('UiAudit.Native' -as [type])) {
Add-Type -ReferencedAssemblies System.Drawing -TypeDefinition @'
using System;
using System.Collections.Generic;
using System.Drawing;
using System.Drawing.Imaging;
using System.Runtime.InteropServices;
using System.Text;

namespace UiAudit
{
    public class CtrlInfo
    {
        public IntPtr Handle;
        public IntPtr Parent;
        public string ClassName;
        public string Text;
        public Rectangle ScreenRect;
        public bool Visible;
        public bool Enabled;
    }

    public static class Native
    {
        [StructLayout(LayoutKind.Sequential)] public struct RECT { public int Left, Top, Right, Bottom; }
        [StructLayout(LayoutKind.Sequential)] public struct POINT { public int X, Y; }

        [DllImport("user32.dll")] public static extern bool EnumWindows(EnumWindowsProc cb, IntPtr p);
        public delegate bool EnumWindowsProc(IntPtr hWnd, IntPtr lParam);
        [DllImport("user32.dll")] public static extern bool EnumChildWindows(IntPtr parent, EnumWindowsProc cb, IntPtr p);
        [DllImport("user32.dll")] public static extern uint GetWindowThreadProcessId(IntPtr hWnd, out uint pid);
        [DllImport("user32.dll")] public static extern bool IsWindowVisible(IntPtr hWnd);
        [DllImport("user32.dll")] public static extern int GetWindowTextLength(IntPtr hWnd);
        [DllImport("user32.dll", CharSet = CharSet.Unicode)] public static extern int GetWindowText(IntPtr hWnd, StringBuilder s, int max);
        [DllImport("user32.dll", CharSet = CharSet.Unicode)] public static extern int GetClassName(IntPtr hWnd, StringBuilder s, int max);
        [DllImport("user32.dll")] public static extern bool GetWindowRect(IntPtr hWnd, out RECT r);
        [DllImport("user32.dll")] public static extern bool GetClientRect(IntPtr hWnd, out RECT r);
        [DllImport("user32.dll")] public static extern bool ClientToScreen(IntPtr hWnd, ref POINT p);
        [DllImport("user32.dll")] public static extern bool IsWindowEnabled(IntPtr hWnd);
        [DllImport("user32.dll")] public static extern bool MoveWindow(IntPtr hWnd, int x, int y, int w, int h, bool repaint);
        [DllImport("user32.dll")] public static extern bool SetWindowPos(IntPtr hWnd, IntPtr after, int x, int y, int w, int h, uint flags);
        [DllImport("user32.dll")] public static extern IntPtr SendMessage(IntPtr hWnd, uint msg, IntPtr w, IntPtr l);
        [DllImport("user32.dll")] public static extern bool PostMessage(IntPtr hWnd, uint msg, IntPtr w, IntPtr l);
        [DllImport("user32.dll")] public static extern bool PrintWindow(IntPtr hWnd, IntPtr hdc, uint flags);
        [DllImport("user32.dll")] public static extern IntPtr GetParent(IntPtr hWnd);

        public const uint WM_CLOSE = 0x0010;
        public const uint BM_CLICK = 0x00F5;

        public static IntPtr FindMainWindow(int pid, int timeoutMs)
        {
            DateTime end = DateTime.UtcNow.AddMilliseconds(timeoutMs);
            IntPtr found = IntPtr.Zero;
            while (DateTime.UtcNow < end)
            {
                IntPtr best = IntPtr.Zero;
                long bestArea = 0;
                EnumWindows(delegate (IntPtr h, IntPtr l)
                {
                    uint p; GetWindowThreadProcessId(h, out p);
                    if ((int)p != pid) return true;
                    if (!IsWindowVisible(h)) return true;
                    if (GetWindowTextLength(h) == 0) return true;
                    RECT r; GetWindowRect(h, out r);
                    long area = (long)(r.Right - r.Left) * (r.Bottom - r.Top);
                    if (area > bestArea) { bestArea = area; best = h; }
                    return true;
                }, IntPtr.Zero);
                if (best != IntPtr.Zero) { found = best; break; }
                System.Threading.Thread.Sleep(120);
            }
            return found;
        }

        public static string TextOf(IntPtr h)
        {
            int n = GetWindowTextLength(h);
            StringBuilder sb = new StringBuilder(n + 2);
            GetWindowText(h, sb, sb.Capacity);
            return sb.ToString();
        }

        public static string ClassOf(IntPtr h)
        {
            StringBuilder sb = new StringBuilder(256);
            GetClassName(h, sb, sb.Capacity);
            return sb.ToString();
        }

        public static List<CtrlInfo> Children(IntPtr root)
        {
            List<CtrlInfo> list = new List<CtrlInfo>();
            EnumChildWindows(root, delegate (IntPtr h, IntPtr l)
            {
                RECT r; GetWindowRect(h, out r);
                CtrlInfo c = new CtrlInfo();
                c.Handle = h;
                c.Parent = GetParent(h);
                c.ClassName = ClassOf(h);
                c.Text = TextOf(h);
                c.ScreenRect = new Rectangle(r.Left, r.Top, r.Right - r.Left, r.Bottom - r.Top);
                c.Visible = IsWindowVisible(h);
                c.Enabled = IsWindowEnabled(h);
                list.Add(c);
                return true;
            }, IntPtr.Zero);
            return list;
        }

        public static Rectangle ClientOnScreen(IntPtr h)
        {
            RECT r; GetClientRect(h, out r);
            POINT p = new POINT(); p.X = 0; p.Y = 0;
            ClientToScreen(h, ref p);
            return new Rectangle(p.X, p.Y, r.Right - r.Left, r.Bottom - r.Top);
        }

        public static bool Capture(IntPtr h, string path)
        {
            RECT wr; if (!GetWindowRect(h, out wr)) return false;
            int w = wr.Right - wr.Left, ht = wr.Bottom - wr.Top;
            if (w <= 0 || ht <= 0) return false;
            using (Bitmap bmp = new Bitmap(w, ht, PixelFormat.Format32bppArgb))
            {
                using (Graphics g = Graphics.FromImage(bmp))
                {
                    IntPtr hdc = g.GetHdc();
                    // 2 = PW_RENDERFULLCONTENT: without it the client area of a
                    // composited (themed) window comes back black on Win10+.
                    bool ok = PrintWindow(h, hdc, 2);
                    g.ReleaseHdc(hdc);
                    if (!ok) return false;
                }
                bmp.Save(path, ImageFormat.Png);
            }
            return true;
        }
    }
}
'@
}

function Get-MainWindow([int]$ProcessId, [int]$TimeoutMs) {
    [UiAudit.Native]::FindMainWindow($ProcessId, $TimeoutMs)
}

function Save-Shot([IntPtr]$Hwnd, [string]$Path) {
    # PrintWindow occasionally returns a black frame when the window is still
    # animating its first paint; retry twice before accepting the result.
    for ($i = 0; $i -lt 3; $i++) {
        if ([UiAudit.Native]::Capture($Hwnd, $Path)) {
            if ((Get-Item -LiteralPath $Path).Length -gt 2048) { return $true }
        }
        Start-Sleep -Milliseconds 250
    }
    return $false
}

function Measure-Window([IntPtr]$Hwnd, [string]$Tag) {
    $client = [UiAudit.Native]::ClientOnScreen($Hwnd)
    $issues = New-Object System.Collections.Generic.List[string]
    # Children() walks every descendant, so each control is checked against the
    # client rectangle of ITS OWN parent. That is the real definition of inside:
    # a memo hanging 40 px over its card is a bug, while a card 400 px below the
    # visible area of a scroll box is just content waiting to be scrolled to.
    $all = [UiAudit.Native]::Children($Hwnd)
    foreach ($k in $all) {
        if (-not $k.Visible) { continue }
        $pc = [UiAudit.Native]::ClassOf($k.Parent)
        if ($pc -match 'ScrollBox|ScrollingWinControl') { continue }
        $pr = [UiAudit.Native]::ClientOnScreen($k.Parent)
        if ($pr.Width -le 0) { continue }
        $parts = @()
        if ($k.ScreenRect.Right - $pr.Right -gt 1) { $parts += "right+$($k.ScreenRect.Right - $pr.Right)" }
        if ($k.ScreenRect.Bottom - $pr.Bottom -gt 1) { $parts += "bottom+$($k.ScreenRect.Bottom - $pr.Bottom)" }
        if ($pr.Left - $k.ScreenRect.Left -gt 1) { $parts += "left+$($pr.Left - $k.ScreenRect.Left)" }
        if ($pr.Top - $k.ScreenRect.Top -gt 1) { $parts += "top+$($pr.Top - $k.ScreenRect.Top)" }
        if ($parts.Count -gt 0) {
            $issues.Add(("OUT {0} '{1}' at {2},{3} {4}x{5} outside parent {6} by {7}" -f `
                $k.ClassName, $k.Text, ($k.ScreenRect.X - $client.X), ($k.ScreenRect.Y - $client.Y),
                $k.ScreenRect.Width, $k.ScreenRect.Height, $pc, ($parts -join ' ')))
        }
    }

    # Two windowed siblings overlapping noticeably. TLabel has no HWND, so this
    # cannot see label-on-label collisions; the screenshot covers those.
    for ($i = 0; $i -lt $all.Count; $i++) {
        $a = $all[$i]
        if (-not $a.Visible) { continue }
        for ($j = $i + 1; $j -lt $all.Count; $j++) {
            $b = $all[$j]
            if (-not $b.Visible) { continue }
            if ($a.Parent -ne $b.Parent) { continue }
            $ix = [Math]::Min($a.ScreenRect.Right, $b.ScreenRect.Right) - [Math]::Max($a.ScreenRect.Left, $b.ScreenRect.Left)
            $iy = [Math]::Min($a.ScreenRect.Bottom, $b.ScreenRect.Bottom) - [Math]::Max($a.ScreenRect.Top, $b.ScreenRect.Top)
            if ($ix -le 2 -or $iy -le 2) { continue }
            $inter = $ix * $iy
            $small = [Math]::Min($a.ScreenRect.Width * $a.ScreenRect.Height, $b.ScreenRect.Width * $b.ScreenRect.Height)
            if ($small -le 0) { continue }
            # 60% of the smaller control is the threshold where the eye reads a
            # mistake rather than a deliberate stack.
            if (($inter / $small) -ge 0.60) {
                $issues.Add(("OVERLAP {0} [{1},{2} {3}x{4}] vs {5} [{6},{7} {8}x{9}] by {10}%" -f `
                    $a.ClassName, ($a.ScreenRect.X - $client.X), ($a.ScreenRect.Y - $client.Y), $a.ScreenRect.Width, $a.ScreenRect.Height, `
                    $b.ClassName, ($b.ScreenRect.X - $client.X), ($b.ScreenRect.Y - $client.Y), $b.ScreenRect.Width, $b.ScreenRect.Height, `
                    [int]($inter / [Math]::Max(1, $small) * 100)))
            }
        }
    }

    return [pscustomobject]@{ Tag = $Tag; Client = $client; Kids = $all; Issues = $issues }
}
$exePath = (Resolve-Path -LiteralPath $Exe).Path
$base = [System.IO.Path]::GetFileNameWithoutExtension($exePath)
New-Item -ItemType Directory -Force -Path $OutDir | Out-Null
$log = Join-Path $OutDir ("{0}.txt" -f $base)

$argList = @()
if ($Args) { $argList = $Args -split '\s+' | Where-Object { $_ } }

$proc = if ($argList.Count -gt 0) {
    Start-Process -FilePath $exePath -ArgumentList $argList -PassThru
} else {
    Start-Process -FilePath $exePath -PassThru
}

$Sizes = @($Sizes | ForEach-Object { ($_ -split ',') } | ForEach-Object { $_.Trim("'").Trim() } | Where-Object { $_ })
$lines = New-Object System.Collections.Generic.List[string]
$lines.Add(("EXE {0}" -f $base))
$lines.Add(("ARGS {0}" -f ($argList -join ' ')))

try {
    $hwnd = Get-MainWindow -ProcessId $proc.Id -TimeoutMs $StartTimeoutMs
    if ($hwnd -eq [IntPtr]::Zero) {
        $lines.Add('RESULT no visible top-level window (startup failure or console app)')
        Write-Host ("{0}: no window" -f $base)
        return
    }
    $lines.Add(("TITLE {0}" -f [UiAudit.Native]::TextOf($hwnd)))
    Start-Sleep -Milliseconds 600

    foreach ($sz in $Sizes) {
        $parts = ($sz -replace '[^0-9xX]', '') -split 'x'
        $w = [int]$parts[0]; $h = [int]$parts[1]
        # Centre on the primary screen so the capture never lands half offscreen.
        $sw = [System.Windows.Forms.Screen]::PrimaryScreen.WorkingArea.Width
        $sh = [System.Windows.Forms.Screen]::PrimaryScreen.WorkingArea.Height
        $x = [Math]::Max(0, [int](($sw - $w) / 2))
        $y = [Math]::Max(0, [int](($sh - $h) / 2))
        [UiAudit.Native]::MoveWindow($hwnd, $x, $y, $w, $h, $true) | Out-Null
        Start-Sleep -Milliseconds $SettleMs

        $client = [UiAudit.Native]::ClientOnScreen($hwnd)
        $tag = "{0}x{1}" -f $w, $h
        $pngName = "{0}_{1}x{2}.png" -f $base, $w, $h
        $png = Join-Path $OutDir $pngName
        $okShot = Save-Shot $hwnd $png

        $m = Measure-Window -Hwnd $hwnd -Tag $tag
        $lines.Add(("SIZE {0} -> client {1}x{2} shot={3}" -f $tag, $client.Width, $client.Height, $okShot))
        if ($m.Issues.Count -eq 0) {
            $lines.Add('  geometry ok')
        } else {
            foreach ($it in $m.Issues) { $lines.Add('  ' + $it) }
        }
        Write-Host ("{0} {1}: {2} issue(s)" -f $base, $tag, $m.Issues.Count)
    }

    # Button inventory: the functional pass needs to know what is on the form.
    $m = Measure-Window -Hwnd $hwnd -Tag 'final'
    $buttons = $m.Kids | Where-Object { $_.ClassName -eq 'Button' -or $_.ClassName -eq 'TButton' }
    foreach ($b in $buttons) {
        $lines.Add(("BUTTON '{0}' enabled={1} visible={2}" -f $b.Text, $b.Enabled, $b.Visible))
    }

    if ($DumpRects) {
        # Depth-first rectangle dump. The overlap report names two controls but
        # not where they sit, so this is the step that turns "TPanel vs TPanel"
        # into "the log card starts 95 px below where the layout thinks it does".
        function Write-Tree([IntPtr]$H, [int]$Depth, $Client) {
            foreach ($k in [UiAudit.Native]::Children($H)) {
                if (-not $k.Visible) { continue }
                $lines.Add(("RECT {0}{1} '{2}' {3},{4} {5}x{6}" -f ('  ' * $Depth), $k.ClassName, $k.Text,
                    ($k.ScreenRect.X - $Client.X), ($k.ScreenRect.Y - $Client.Y),
                    $k.ScreenRect.Width, $k.ScreenRect.Height))
                if ($Depth -lt 3) { Write-Tree $k.Handle ($Depth + 1) $Client }
            }
        }
        Write-Tree $hwnd 0 $m.Client
    }

    if ($ClickAll) {
        $n = 0
        $list = $buttons | Where-Object { $_.Visible -and $_.Enabled }
        foreach ($b in $list) {
            if ($b.Text -match '关闭|退出|结束程序') {
                $lines.Add(("SKIPCLICK '{0}' (would close the window)" -f $b.Text))
                continue
            }
            if ($proc.HasExited) { $lines.Add('PROCESS exited before click'); break }
            $n++
            $lines.Add(("CLICK {0} '{1}'" -f $n, $b.Text))
            [UiAudit.Native]::SendMessage($b.Handle, [UiAudit.Native]::BM_CLICK, [IntPtr]::Zero, [IntPtr]::Zero) | Out-Null
            Start-Sleep -Milliseconds 1100
            if ($proc.HasExited) { $lines.Add('PROCESS exited after click (crash or self-close)'); break }
            $safe = ($b.Text -replace '[\\/:*?"<>|\s]', '_')
            if ($safe.Length -gt 18) { $safe = $safe.Substring(0, 18) }
            $png = Join-Path $OutDir ("{0}_btn{1}_{2}.png" -f $base, $n, $safe)
            Save-Shot $hwnd $png | Out-Null
            # A modal dialog would block the form; report it instead of clicking
            # into a disabled UI and calling the rest of the pass a success.
            $dlg = [UiAudit.Native]::FindMainWindow($proc.Id, 300)
            if ($dlg -ne [IntPtr]::Zero -and $dlg -ne $hwnd) {
                $lines.Add(("DIALOG after '{0}': {1}" -f $b.Text, [UiAudit.Native]::TextOf($dlg)))
            }
        }
        $lines.Add(("CLICKED {0} button(s)" -f $n))
    }
    if ($ClickPattern) {
        foreach ($b in ($buttons | Where-Object { $_.Text -match $ClickPattern -and $_.Visible -and $_.Enabled })) {
            $lines.Add(("CLICK '{0}'" -f $b.Text))
            [UiAudit.Native]::SendMessage($b.Handle, [UiAudit.Native]::BM_CLICK, [IntPtr]::Zero, [IntPtr]::Zero) | Out-Null
            Start-Sleep -Milliseconds 1200
            $png = Join-Path $OutDir ("{0}_click_{1}.png" -f $base, ($b.Text -replace '[\\/:*?"<>|]', '_'))
            Save-Shot $hwnd $png | Out-Null
        }
    }
}
finally {
    if (-not $KeepOpen) {
        if ($hwnd -ne $null -and $hwnd -ne [IntPtr]::Zero) {
            [UiAudit.Native]::PostMessage($hwnd, [UiAudit.Native]::WM_CLOSE, [IntPtr]::Zero, [IntPtr]::Zero) | Out-Null
            if (-not $proc.WaitForExit(3000)) { try { $proc.Kill() } catch { } }
        } else {
            try { if (-not $proc.HasExited) { $proc.Kill() } } catch { }
        }
    }
    Set-Content -LiteralPath $log -Value ($lines -join "`r`n") -Encoding UTF8
}