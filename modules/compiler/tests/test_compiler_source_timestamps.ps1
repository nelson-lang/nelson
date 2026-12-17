# Copyright (c) 2026-present Allan CORNET (Nelson)
# SPDX-License-Identifier: LGPL-3.0-or-later
param([Parameter(Mandatory)][string]$Directory)
$ErrorActionPreference = 'Stop'
$allowed = [IO.Path]::GetTempPath()
$target = (Resolve-Path -LiteralPath $Directory).Path
if (-not $target.StartsWith($allowed, [StringComparison]::OrdinalIgnoreCase)) {
    throw 'Source timestamp checks must stay under temporary directory.'
}
function Get-ContentHash([string]$Path) {
    $stream = [IO.File]::OpenRead($Path)
    $hasher = [Security.Cryptography.SHA256]::Create()
    try {
        return [BitConverter]::ToString($hasher.ComputeHash($stream)).Replace('-', '')
    }
    finally {
        $hasher.Dispose()
        $stream.Dispose()
    }
}
foreach ($file in Get-ChildItem -LiteralPath $target -File) {
    if ($file.Attributes -band [IO.FileAttributes]::ReparsePoint) { throw 'Ordinary source files required.' }
    $before = Get-ContentHash $file.FullName
    $file.LastWriteTimeUtc = [datetime]::new(2001, 1, 1, 0, 0, 0, [DateTimeKind]::Utc)
    if ((Get-ContentHash $file.FullName) -cne $before) { throw 'Source contents changed.' }
}
'SOURCE_TIMESTAMPS_OK'
