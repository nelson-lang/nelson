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
% In a flat axes the order of drawing decides what covers what. The frame tells, for
% each curve, how many patches were drawn before it.
f = figure('Visible', 'off', 'Position', [100 100 640 520], 'Color', [1 1 1]);
ax = axes('Parent', f);
plot([0 1.5], [0.2 0.2], 'b', 'LineWidth', 6);
hold on;
fill([0 1 1 0], [0 0 1 1], 'r', 'LineWidth', 12);
fill([0.5 1.5 1.5 0.5], [0.5 0.5 1.5 1.5], 'g', 'LineWidth', 1);
plot([0 1.5], [0.75 0.75], 'k', 'LineWidth', 6);
axis(ax, [0 1.5 0 1.5]);
frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
assert_isequal(numel(frame.webglMeshes), 2);
before = [];
for k = 1:numel(frame.primitives)
  p = frame.primitives{k};
  if strcmp(p.kind, 'polyline') && isfield(p, 'part') && p.part == 11
    if isfield(p, 'after')
      before(end + 1) = p.after;
    else
      before(end + 1) = 0;
    end
  end
end
assert_isequal(before, [0 2]);
%=============================================================================
% The picture follows that order: each object covers those drawn before it.
fr = getframe(ax);
img = double(fr.cdata);
[h, w, ~] = size(img);
colorAt = @(x, y) squeeze(img(round(h - y / 1.5 * (h - 1)), round(1 + x / 1.5 * (w - 1)), :))';
isColor = @(c, r, g, b) all(abs(c - 255 * [r g b]) < 60);
% The first curve is under the first patch, and shows beside it.
assert_istrue(isColor(colorAt(0.25, 0.2), 1, 0, 0));
assert_istrue(isColor(colorAt(1.25, 0.2), 0, 0, 1));
% The second patch covers the first one and its wide edge.
assert_istrue(isColor(colorAt(0.75, 0.6), 0, 1, 0));
assert_istrue(isColor(colorAt(0.75, 1.0), 0, 1, 0));
% The last curve is over both patches.
assert_istrue(isColor(colorAt(0.25, 0.75), 0, 0, 0));
assert_istrue(isColor(colorAt(1.25, 0.75), 0, 0, 0));
close(f);
%=============================================================================
