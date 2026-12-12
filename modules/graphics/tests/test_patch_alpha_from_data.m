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
% FaceAlpha and EdgeAlpha 'flat' / 'interp' read FaceVertexAlphaData through the
% AlphaDataMapping, the axes ALim and the alphamap; a solid color keeps its color.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 400 400], 'Color', 'w');
ax = axes(f, 'Position', [0 0 1 1], 'XLim', [0 2], 'YLim', [0 2], 'Visible', 'off');
p1 = patch(ax, [0 1 1 0], [0 0 1 1], 'r', 'FaceVertexAlphaData', [0; 0.3; 0.6; 1], ...
  'FaceAlpha', 'interp', 'EdgeColor', 'none');
p2 = patch(ax, [1 2 2 1], [0 0 1 1], 'r', 'FaceVertexAlphaData', 0.2, ...
  'FaceAlpha', 'flat', 'EdgeColor', 'none');
p3 = patch(ax, [0.2 1.8 1.8 0.2], [1.2 1.2 1.8 1.8], 'w', 'FaceColor', 'none', ...
  'EdgeColor', 'k', 'LineWidth', 8, 'FaceVertexAlphaData', 0.3, 'EdgeAlpha', 'flat');
assert_isequal(ax.ALim, [0 1]);
img = double(getframe(f).cdata);
[h, w, ~] = size(img);
pixel = @(x, y) squeeze(img(round(h * (1 - y / 2)), round(w * x / 2), :))';
% interp: transparent at the vertex of alpha 0, near opaque at the vertex of alpha 1
assert_istrue(all(pixel(0.04, 0.04) > 235));
near = pixel(0.04, 0.96);
assert_istrue(near(1) > 230 && near(2) < 60 && near(3) < 60);
% flat: one alpha (0.2) over the whole face
flat = pixel(1.5, 0.5);
assert_isapprox(flat, [255 204 204], 6);
% flat edge: black at alpha 0.3
edge = pixel(1, 1.2);
assert_isapprox(edge, [178 178 178], 10);
%=============================================================================
% the alphamap and ALim map the data
ax.Alphamap = [1 1];
img = double(getframe(f).cdata);
assert_istrue(all(squeeze(img(round(h * (1 - 0.04 / 2)), round(w * 0.04 / 2), :)) < [260; 60; 60]));
close(f);
%=============================================================================
