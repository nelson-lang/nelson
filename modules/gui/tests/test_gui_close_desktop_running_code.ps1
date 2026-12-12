#==============================================================================
# Copyright (c) 2026-present Allan CORNET (Nelson)
#==============================================================================
# This file is part of Nelson.
#==============================================================================
# LICENCE_BLOCK_BEGIN
# SPDX-License-Identifier: LGPL-3.0-or-later
# LICENCE_BLOCK_END
#==============================================================================
# Starts nelson-gui on a command, closes its desktop window once the figure
# named FigureName is shown, and checks that the whole session ends.
#==============================================================================
param(
  [Parameter(Mandatory = $true)][string]$Executable,
  [Parameter(Mandatory = $true)][string]$Command,
  [Parameter(Mandatory = $true)][string]$FigureName,
  [int]$TimeoutSeconds = 30
)
$ErrorActionPreference = 'Stop'
Add-Type @"
using System;
using System.Text;
using System.Collections.Generic;
using System.Runtime.InteropServices;
public static class NelsonDesktopWindows {
  public delegate bool EnumProc(IntPtr h, IntPtr l);
  [DllImport("user32.dll")] public static extern bool EnumWindows(EnumProc cb, IntPtr l);
  [DllImport("user32.dll")] public static extern uint GetWindowThreadProcessId(IntPtr h, out uint pid);
  [DllImport("user32.dll", CharSet = CharSet.Unicode)] public static extern int GetWindowText(IntPtr h, StringBuilder s, int n);
  [DllImport("user32.dll")] public static extern bool IsWindowVisible(IntPtr h);
  [DllImport("user32.dll")] public static extern bool PostMessage(IntPtr h, uint m, IntPtr w, IntPtr l);
  public static Dictionary<IntPtr, string> List(uint pid) {
    var windows = new Dictionary<IntPtr, string>();
    EnumWindows((h, l) => {
      uint owner;
      GetWindowThreadProcessId(h, out owner);
      if (owner == pid && IsWindowVisible(h)) {
        var title = new StringBuilder(512);
        GetWindowText(h, title, 512);
        windows[h] = title.ToString();
      }
      return true;
    }, IntPtr.Zero);
    return windows;
  }
}
"@
function Get-WebViewChildren([int]$root) {
  $all = @(Get-CimInstance Win32_Process -Filter "Name='msedgewebview2.exe'")
  $parents = @($root)
  $children = @()
  do {
    $found = @($all | Where-Object { $parents -contains $_.ParentProcessId -and $children -notcontains $_.ProcessId } | ForEach-Object { [int]$_.ProcessId })
    $children += $found
    $parents += $found
  } while ($found.Count -gt 0)
  return $children
}
$arguments = @('--quiet', '--no-ipc', '--no-user-startup', "--execute=`"$Command`"")
$process = Start-Process -FilePath $Executable -ArgumentList $arguments -PassThru
$desktop = [IntPtr]::Zero
$deadline = (Get-Date).AddSeconds(120)
while ((Get-Date) -lt $deadline -and -not $process.HasExited) {
  $windows = [NelsonDesktopWindows]::List([uint32]$process.Id)
  $figureShown = @($windows.Values | Where-Object { $_ -eq $FigureName }).Count -gt 0
  $others = @($windows.Keys | Where-Object { $windows[$_] -ne $FigureName })
  if ($figureShown -and $others.Count -gt 0) {
    $desktop = $others[0]
    break
  }
  Start-Sleep -Milliseconds 250
}
if ($desktop -eq [IntPtr]::Zero) {
  if (-not $process.HasExited) { Stop-Process -Id $process.Id -Force }
  Write-Output "desktop or figure window not found"
  exit 2
}
# Let the code run before the desktop goes away.
Start-Sleep -Seconds 2
$children = Get-WebViewChildren $process.Id
[void][NelsonDesktopWindows]::PostMessage($desktop, 0x0010, [IntPtr]::Zero, [IntPtr]::Zero)
if (-not $process.WaitForExit($TimeoutSeconds * 1000)) {
  Stop-Process -Id $process.Id -Force
  Write-Output "session still running $TimeoutSeconds s after the desktop was closed"
  exit 3
}
$deadline = (Get-Date).AddSeconds(15)
do {
  $left = @($children | Where-Object { Get-Process -Id $_ -ErrorAction SilentlyContinue })
  if ($left.Count -eq 0) { break }
  Start-Sleep -Milliseconds 250
} while ((Get-Date) -lt $deadline)
if ($left.Count -gt 0) {
  Write-Output "webview processes left after the session ended: $($left -join ', ')"
  exit 4
}
Write-Output "session ended"
exit 0
