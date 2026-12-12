%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% A streamed frame carries a surface array only when that array changed.
f = figure('Visible', 'off');
[X, Y] = meshgrid(linspace(-3, 3, 30), linspace(-2, 2, 20));
Z = sin(X) .* cos(Y);
h = surf(X, Y, Z);
bytes = nelson.graphics.internal.webFigureFrame(f, true);
headerLength = double(typecast(bytes(5:8), 'uint32'));
header = jsondecode(char(bytes(9:8 + headerLength)));
grid = header.surfaceGrids;
assert_isequal(grid.rows, 20);
assert_isequal(grid.cols, 30);
assert_istrue(isfield(grid.x, 'bin'));
assert_istrue(isfield(grid.y, 'bin'));
assert_istrue(isfield(grid.z, 'bin'));
assert_istrue(isfield(grid.colormap, 'bin'));
assert_isequal(grid.color, 'z');
assert_isequal(grid.z.bin(2), 20 * 30 * 4);
% The Z array is float32, row by row, relative to its offset.
first = 8 + headerLength + grid.z.bin(1) + 1;
sent = typecast(bytes(first:first + grid.z.bin(2) - 1), 'single');
expected = single(reshape(Z', 1, []) - grid.z.offset);
assert_isapprox(double(sent), double(expected), 1e-6);
revisionX = grid.x.revision;
revisionZ = grid.z.revision;
%=============================================================================
% Nothing changed: the frame names the arrays without their bytes.
bytes = nelson.graphics.internal.webFigureFrame(f, true);
headerLength = double(typecast(bytes(5:8), 'uint32'));
grid = jsondecode(char(bytes(9:8 + headerLength))).surfaceGrids;
assert_isfalse(isfield(grid.x, 'bin'));
assert_isfalse(isfield(grid.z, 'bin'));
assert_isfalse(isfield(grid.colormap, 'bin'));
%=============================================================================
% Only ZData changed: only the Z array travels.
set(h, 'ZData', Z + 1);
bytes = nelson.graphics.internal.webFigureFrame(f, true);
headerLength = double(typecast(bytes(5:8), 'uint32'));
grid = jsondecode(char(bytes(9:8 + headerLength))).surfaceGrids;
assert_isfalse(isfield(grid.x, 'bin'));
assert_isfalse(isfield(grid.y, 'bin'));
assert_istrue(isfield(grid.z, 'bin'));
assert_isfalse(isfield(grid.colormap, 'bin'));
assert_isequal(grid.x.revision, revisionX);
assert_isfalse(isequal(grid.z.revision, revisionZ));
assert_istrue(numel(bytes) < 2 * 20 * 30 * 4 + 20000);
%=============================================================================
% A new view sends no array at all.
view(40, 20);
bytes = nelson.graphics.internal.webFigureFrame(f, true);
headerLength = double(typecast(bytes(5:8), 'uint32'));
grid = jsondecode(char(bytes(9:8 + headerLength))).surfaceGrids;
assert_isfalse(isfield(grid.x, 'bin'));
assert_isfalse(isfield(grid.z, 'bin'));
%=============================================================================
% A full frame always carries every array.
bytes = nelson.graphics.internal.webFigureFrame(f);
headerLength = double(typecast(bytes(5:8), 'uint32'));
grid = jsondecode(char(bytes(9:8 + headerLength))).surfaceGrids;
assert_istrue(isfield(grid.x, 'bin'));
assert_istrue(isfield(grid.z, 'bin'));
assert_istrue(isfield(grid.colormap, 'bin'));
close(f);
%=============================================================================
