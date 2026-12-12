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
% Dashed edges stay on the grid path: the frame carries their dash pattern in pixels.
f = figure('Visible', 'off');
h = surf(peaks(12));
set(h, 'LineStyle', '--', 'LineWidth', 1.5);
frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
grid = frame.surfaceGrids(1);
assert_isequal(numel(grid.edgeDash), 2);
% 1.5 points wide: the dash is at its floor of 8 points, the gap follows the width.
assert_isapprox(grid.edgeDash', [8 6] * 96 / 72, 1e-9);
set(h, 'LineStyle', '-');
frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
assert_isfalse(isfield(frame.surfaceGrids(1), 'edgeDash'));
close(f);
%=============================================================================
% A textured surface is a grid too, with its image as a resource of the frame.
f = figure('Visible', 'off');
[X, Y] = meshgrid(1:6, 1:5);
checker = double(mod(floor((0:7)' / 2) + floor((0:9) / 2), 2));
h = surf(X, Y, X + Y, 'FaceColor', 'texturemap', 'CData', checker, 'EdgeColor', 'none');
bytes = nelson.graphics.internal.webFigureFrame(f, true);
headerLength = double(typecast(bytes(5:8), 'uint32'));
grid = jsondecode(char(bytes(9:8 + headerLength))).surfaceGrids;
assert_isequal(grid.rows, 5);
assert_isequal(grid.cols, 6);
assert_isequal(grid.faceMode, 'color');
assert_istrue(isfield(grid, 'texture'));
assert_isequal(grid.texture.width, 10);
assert_isequal(grid.texture.height, 8);
assert_isequal(grid.texture.bin(2), 10 * 8 * 4);
% The image is RGBA, row by row.
first = 8 + headerLength + grid.texture.bin(1) + 1;
pixels = reshape(bytes(first:first + grid.texture.bin(2) - 1), 4, 10, 8);
assert_istrue(all(pixels(4, :, :) == 255, 'all'));
assert_isfalse(isequal(pixels(1, 1, 1), pixels(1, 3, 1)));
% Unchanged: the next frame names the image without its bytes.
bytes = nelson.graphics.internal.webFigureFrame(f, true);
headerLength = double(typecast(bytes(5:8), 'uint32'));
grid = jsondecode(char(bytes(9:8 + headerLength))).surfaceGrids;
assert_isfalse(isfield(grid.texture, 'bin'));
% A new image travels again.
set(h, 'CData', 1 - checker);
bytes = nelson.graphics.internal.webFigureFrame(f, true);
headerLength = double(typecast(bytes(5:8), 'uint32'));
grid = jsondecode(char(bytes(9:8 + headerLength))).surfaceGrids;
assert_istrue(isfield(grid.texture, 'bin'));
close(f);
%=============================================================================
