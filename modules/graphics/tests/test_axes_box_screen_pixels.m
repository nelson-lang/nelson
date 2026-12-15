%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
% <--RELEASE ONLY-->
%=============================================================================
skip_if_portable_graphics_backend('native figure windows are not available.');
%=============================================================================
% The edges of the plot box fall between screen pixels. A box line no wider than a
% screen pixel fills the pixel inside each edge; a wider one is centred on the edge.
[img, edges] = boxFrame(0.5);
[top, mid] = middleRowAndColumn(img);
assert_isapprox(darkestIndex(img(mid, :), edges(1) + 1), edges(1) + 1, 0, 1);
assert_isapprox(darkestIndex(img(mid, :), edges(2)), edges(2), 0, 1);
assert_isapprox(darkestIndex(img(:, top)', edges(3) + 1), edges(3) + 1, 0, 1);
%=============================================================================
[img, edges] = boxFrame(1);
[top, mid] = middleRowAndColumn(img);
assert_isapprox(inkCentre(img(mid, :), edges(1)), edges(1) + 0.5, 0.15);
assert_isapprox(inkCentre(img(mid, :), edges(2)), edges(2) + 0.5, 0.15);
assert_isapprox(inkCentre(img(:, top)', edges(3)), edges(3) + 0.5, 0.15);
%=============================================================================
% Data at the lower x limit lands on the left edge.
f = figure('Visible', 'off', 'Position', [100 100 560 420], 'Color', 'w');
ax = axes(f, 'XLim', [0 1], 'YLim', [0 1], 'Visible', 'off');
plot(ax, [0 0], [0.2 0.8], 'k-', 'LineWidth', 3, 'Clipping', 'off');
ax.XLim = [0 1];
ax.YLim = [0 1];
edges = screenEdges(f, ax);
fr = getframe(f);
close(f);
img = 1 - double(rgb2gray(fr.cdata)) / 255;
[~, mid] = middleRowAndColumn(img);
assert_isapprox(inkCentre(img(mid, :), edges(1)), edges(1) + 0.5, 0.15);
%=============================================================================
function [img, edges] = boxFrame(lineWidth)
  f = figure('Visible', 'off', 'Position', [100 100 560 420], 'Color', 'w');
  ax = axes(f, 'Box', 'on', 'XTick', [], 'YTick', [], 'LineWidth', lineWidth, ...
    'XColor', 'k', 'YColor', 'k');
  edges = screenEdges(f, ax);
  fr = getframe(f);
  close(f);
  img = 1 - double(rgb2gray(fr.cdata)) / 255;
end
%=============================================================================
function edges = screenEdges(f, ax)
  % [left right top] edges of the plot box, in screen pixels from the top left corner
  drawnow();
  pos = getpixelposition(ax);
  fig = getpixelposition(f);
  ratio = f.DevicePixelRatio;
  left = pos(1) - 1;
  right = left + pos(3);
  top = fig(4) - (pos(2) - 1 + pos(4));
  edges = round([left right top] * ratio);
end
%=============================================================================
function [col, row] = middleRowAndColumn(img)
  row = round(size(img, 1) / 2);
  col = round(size(img, 2) / 2);
end
%=============================================================================
function index = darkestIndex(profile, around)
  window = (around - 3):(around + 3);
  [~, k] = max(profile(window));
  index = window(k);
end
%=============================================================================
function centre = inkCentre(profile, around)
  window = (around - 4):(around + 5);
  ink = profile(window);
  ink(ink < 0.03) = 0;
  centre = sum(window .* ink) / sum(ink);
end
%=============================================================================
