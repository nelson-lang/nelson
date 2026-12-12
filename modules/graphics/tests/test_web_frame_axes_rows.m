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
% The flat primitives of an axes sit on the rectangle of its Position, in top-origin
% pixels of the frame: the clip, the background and the box agree with it.
W = 500;
H = 300;
position = [51 41 300 200];
f = figure('Visible', 'off', 'Position', [100 100 W H], 'Color', [1 1 1]);
ax = axes('Parent', f, 'Units', 'pixels', 'Position', position, 'Color', [1 0 0], ...
  'XTick', [], 'YTick', [], 'XLim', [0 1], 'YLim', [0 1], 'Box', 'on');
x = position(1) - 1;
y = position(2) - 1;
w = position(3);
h = position(4);
% the edges fall between screen pixels
ratio = f.DevicePixelRatio;
screenEdge = @(v) floor(v * ratio + 0.5 + 1e-9) / ratio;
w = screenEdge(x + w) - screenEdge(x);
h = screenEdge(y + h) - screenEdge(y);
x = screenEdge(x);
y = screenEdge(y);
expected = [x, H - (y + h), w, h];
frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
clips = [];
edgesX = [];
edgesY = [];
lines = 0;
for k = 1:numel(frame.primitives)
  p = frame.primitives{k};
  if strcmp(p.kind, 'clip') && ~isfield(p, 'axes')
    clips(end + 1, :) = [p.x, p.y, p.w, p.h];
  elseif isfield(p, 'axes') && isfield(p, 'part') && p.part == 1 && strcmp(p.kind, 'polygon')
    xy = double(typecast(uint8(nelson.io.base64decode(p.pointsB64)), 'single'));
    xy = reshape(xy, 2, []);
    edgesX = [edgesX; xy(1, :)'];
    edgesY = [edgesY; xy(2, :)'];
  elseif isfield(p, 'axes') && isfield(p, 'part') && p.part == 3 && strcmp(p.kind, 'line')
    edgesX = [edgesX; p.x1; p.x2];
    edgesY = [edgesY; p.y1; p.y2];
    lines = lines + 1;
  end
end
assert_istrue(any(all(abs(clips - expected) < 1e-4, 2)));
assert_isequal(lines, 4);
nearEdge = @(v, a, b) all(min(abs(v - a), abs(v - b)) <= 0.5 + 1e-6);
assert_istrue(nearEdge(edgesX, expected(1), expected(1) + w));
assert_istrue(nearEdge(edgesY, expected(2), expected(2) + h));
%=============================================================================
% A patch covering the limits fills the rows of the rectangle, top and bottom alike.
set(ax, 'Visible', 'off');
hold(ax, 'on');
fill(ax, [0 1 1 0], [0 0 1 1], [0 0 1], 'EdgeColor', 'none');
fr = getframe(f);
img = double(fr.cdata);
s = size(img, 1) / H;
column = squeeze(img(:, round((x + w / 2) * s), :));
isBlue = column(:, 3) > 200 & column(:, 1) < 60;
rows = find(isBlue) - 1;
assert_isequal(numel(rows), max(rows) - min(rows) + 1);
topMargin = min(rows) - expected(2) * s;
bottomMargin = (expected(2) + h) * s - 1 - max(rows);
assert_istrue(abs(topMargin) <= 1 && abs(bottomMargin) <= 1);
assert_istrue(abs(topMargin - bottomMargin) <= 1e-9);
close(f);
%=============================================================================
