%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 4-->
% <--ADV-CLI MODE-->
%=============================================================================
% A surface face whose color is not a number is not drawn: a 'flat' face by its own
% value, an 'interp' face by any of its corners. An 'interp' face is cut into two
% triangles along the diagonal from (row + 1, column) to (row, column + 1).
%=============================================================================
C = magic(4);
C(2, 3) = NaN;
% flat: only the cell of the NaN value (x 3..4, y 2..3) shows the axes color
[frame, toPixel] = surfaceFrame(C, 'flat');
asserts.istrue(isWhite(frame, toPixel(3.5, 2.5)));
asserts.isfalse(isWhite(frame, toPixel(2.5, 2.5)));
asserts.isfalse(isWhite(frame, toPixel(3.5, 1.5)));
asserts.isfalse(isWhite(frame, toPixel(1.5, 1.5)));
% interp: the four cells around the NaN corner (x 3, y 2) are left out
[frame, toPixel] = surfaceFrame(C, 'interp');
asserts.istrue(isWhite(frame, toPixel(2.5, 1.5)));
asserts.istrue(isWhite(frame, toPixel(3.5, 1.5)));
asserts.istrue(isWhite(frame, toPixel(2.5, 2.5)));
asserts.istrue(isWhite(frame, toPixel(3.5, 2.5)));
asserts.isfalse(isWhite(frame, toPixel(1.5, 1.5)));
asserts.isfalse(isWhite(frame, toPixel(1.5, 3.5)));
% interp triangles: one corner at 1 lights its own triangle only
f = figure('Visible', 'off', 'Position', [100 100 400 400]);
ax = axes(f, 'Units', 'pixels', 'Position', [50 50 300 300]);
surf(ax, zeros(2), [1 0; 0 0], 'FaceColor', 'interp', 'EdgeColor', 'none');
view(ax, 2);
colormap(ax, gray(256));
clim(ax, [0 1]);
xlim(ax, [1 2]);
ylim(ax, [1 2]);
drawnow();
frame = getframe(f).cdata;
scale = size(frame, 2) / 400;
height = size(frame, 1);
toPixel = @(x, y) [height - round((50 + (y - 1) * 300) * scale), round((50 + (x - 1) * 300) * scale)];
lowerPixel = toPixel(1.3, 1.3);
upperPixel = toPixel(1.3, 1.7);
lower = double(frame(lowerPixel(1), lowerPixel(2), 1));
upper = double(frame(upperPixel(1), upperPixel(2), 1));
asserts.istrue(abs(lower - 102) <= 8);
asserts.istrue(upper <= 8);
close(f);
%=============================================================================
function [frame, toPixel] = surfaceFrame(C, faceColor)
  f = figure('Visible', 'off', 'Position', [100 100 400 400]);
  ax = axes(f, 'Units', 'pixels', 'Position', [50 50 300 300]);
  surf(ax, zeros(4), C, 'FaceColor', faceColor, 'EdgeColor', 'none');
  view(ax, 2);
  colormap(ax, [0 0 0.6; 0 0.5 0; 0.6 0 0]);
  grid(ax, 'off');
  xlim(ax, [1 4]);
  ylim(ax, [1 4]);
  drawnow();
  frame = getframe(f).cdata;
  scale = size(frame, 2) / 400;
  height = size(frame, 1);
  toPixel = @(x, y) [height - round((50 + (y - 1) * 100) * scale), round((50 + (x - 1) * 100) * scale)];
  close(f);
end
%=============================================================================
function tf = isWhite(frame, rc)
  tf = all(double(squeeze(frame(rc(1), rc(2), :))) >= 250);
end
%=============================================================================
