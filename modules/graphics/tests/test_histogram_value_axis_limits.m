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
% Automatic limits of a histogram: the value ruler follows the ticks, the bin
% ruler spans the edges with a 5 % margin (values measured on the reference).
%=============================================================================
counts = {[2 18 31 34 14 1], [2 18 31 36 14 1], [3 7 2], [1 2 3 97], [5 5 5], [0.3 0.2], [12 3 9 41]};
yExpected = {[0 35], [0 40], [0 7], [0 100], [0 5], [0 0.3], [0 45]};
for k = 1:numel(counts)
  f = figure('Visible', 'off');
  ax = axes(f);
  edges = 0:numel(counts{k});
  histogram(ax, 'BinEdges', edges, 'BinCounts', counts{k});
  drawnow();
  span = edges(end) - edges(1);
  asserts.isapprox(ax.YLim, yExpected{k}, 1e-12);
  asserts.isapprox(ax.XLim, [edges(1) - 0.05 * span, edges(end) + 0.05 * span], 1e-12);
  delete(f);
end
%=============================================================================
% horizontal: the rulers swap
f = figure('Visible', 'off');
ax = axes(f);
histogram(ax, 'BinEdges', 0:4, 'BinCounts', [12 3 9 41], 'Orientation', 'horizontal');
drawnow();
asserts.isapprox(ax.XLim, [0 45], 1e-12);
asserts.isapprox(ax.YLim, [-0.2 4.2], 1e-12);
delete(f);
%=============================================================================
% probability normalization
f = figure('Visible', 'off');
ax = axes(f);
histogram(ax, [1 1 2 3 4 5 5 6], [0 2 4 6], 'Normalization', 'probability');
drawnow();
asserts.isapprox(ax.YLim, [0 0.5], 1e-12);
asserts.isapprox(ax.XLim, [-0.3 6.3], 1e-12);
delete(f);
%=============================================================================
% a manual limit method is kept
f = figure('Visible', 'off');
ax = axes(f);
histogram(ax, 'BinEdges', 0:4, 'BinCounts', [12 3 9 41]);
ax.YLimitMethod = 'tight';
drawnow();
asserts.isapprox(ax.YLim, [0 41], 1e-12);
delete(f);
%=============================================================================
