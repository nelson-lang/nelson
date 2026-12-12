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
% A new colormap or new colour limits send no surface array.
f = figure('Visible', 'off');
surf(peaks(25));
bytes = nelson.graphics.internal.webFigureFrame(f, true);
headerLength = double(typecast(bytes(5:8), 'uint32'));
grid = jsondecode(char(bytes(9:8 + headerLength))).surfaceGrids;
assert_istrue(isfield(grid.colormap, 'bin'));
revision = grid.colormap.revision;
climBefore = grid.clim;
%=============================================================================
colormap(jet(16));
bytes = nelson.graphics.internal.webFigureFrame(f, true);
headerLength = double(typecast(bytes(5:8), 'uint32'));
grid = jsondecode(char(bytes(9:8 + headerLength))).surfaceGrids;
assert_isfalse(isfield(grid.x, 'bin'));
assert_isfalse(isfield(grid.y, 'bin'));
assert_isfalse(isfield(grid.z, 'bin'));
assert_istrue(isfield(grid.colormap, 'bin'));
assert_isequal(grid.colormap.count, 16);
assert_isequal(grid.colormap.bin(2), 16 * 4);
assert_isfalse(isequal(grid.colormap.revision, revision));
% The colormap is sent as RGBA bytes; the first jet(16) row is dark blue.
first = 8 + headerLength + grid.colormap.bin(1) + 1;
rgba = double(bytes(first:first + 3));
map = jet(16);
assert_isequal(rgba(1:3), round(255 * map(1, :)));
assert_isequal(rgba(4), 255);
%=============================================================================
caxis([-2, 2]);
bytes = nelson.graphics.internal.webFigureFrame(f, true);
headerLength = double(typecast(bytes(5:8), 'uint32'));
grid = jsondecode(char(bytes(9:8 + headerLength))).surfaceGrids;
assert_isfalse(isfield(grid.z, 'bin'));
assert_isfalse(isfield(grid.colormap, 'bin'));
assert_isequal(grid.clim(:)', [-2, 2]);
assert_isfalse(isequal(grid.clim(:)', climBefore(:)'));
close(f);
%=============================================================================
