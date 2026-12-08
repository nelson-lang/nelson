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
% the words are packed in an oval without meeting, largest first, in pixels
words = {'alpha', 'beta', 'gamma', 'delta', 'epsilon', 'zeta', 'eta', 'theta', 'iota', ...
  'kappa', 'lambda', 'mu', 'nu', 'xi', 'omicron', 'pi', 'rho', 'sigma', 'tau', 'upsilon', ...
  'phi', 'chi', 'psi', 'omega'};
sizes = [100 80 70 60 55 50 45 40 35 30 28 26 24 22 20 18 16 14 12 10 9 8 7 6];
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
h = wordcloud(words, sizes);
t = findall(f, 'Type', 'text');
asserts.isequal(numel(t), 24);
names = arrayfun(@(x) char(x.String), t, 'UniformOutput', false);
fontOf = @(w) t(strcmp(names, w)).FontSize;
% largest 0.1562 of the 557-pixel layout width, smallest 0.092 of the largest
asserts.isequal(fontOf('alpha'), 87);
asserts.isequal(fontOf('omega'), 8);
asserts.isequal(char(t(1).FontUnits), 'pixels');
ax = findall(f, 'Type', 'axes');
asserts.isapprox(ax(1).XLim, [-278.5 278.5], 1e-12);
asserts.isapprox(ax(1).YLim, [-208.5 208.5], 1e-12);
asserts.isapprox(ax(1).Position, [0 0 1 1], 1e-12);
assert_packed(t, ax(1));
% the largest word sits at the center
alpha = t(strcmp(names, 'alpha'));
asserts.istrue(all(abs(alpha.Position(1:2)) < 20));
positions = reshape(cell2mat(get(t, {'Position'})), [], 3);
fontSizes = sort([t.FontSize]);
%=============================================================================
% another LayoutNum moves the words, not their sizes
h.LayoutNum = 2;
t2 = findall(f, 'Type', 'text');
asserts.isequal(sort([t2.FontSize]), fontSizes);
asserts.isfalse(isequal(reshape(cell2mat(get(t2, {'Position'})), [], 3), positions));
assert_packed(t2, ax(1));
h.LayoutNum = 1;
%=============================================================================
% a resized figure is laid out again
f.Position = [100 100 800 600];
feval(f.SizeChangedFcn, f, []);
t = findall(f, 'Type', 'text');
names = arrayfun(@(x) char(x.String), t, 'UniformOutput', false);
asserts.istrue(abs(t(strcmp(names, 'alpha')).FontSize - 0.1562 * 797) <= 1);
asserts.isapprox(ax(1).XLim, [-398.5 398.5], 1e-12);
assert_packed(t, ax(1));
%=============================================================================
% new sizes are laid out again
h.SizeData = fliplr(sizes);
t = findall(f, 'Type', 'text');
names = arrayfun(@(x) char(x.String), t, 'UniformOutput', false);
asserts.istrue(t(strcmp(names, 'omega')).FontSize > t(strcmp(names, 'alpha')).FontSize);
close(f);
%=============================================================================
% a title takes a 21-pixel band above the layout
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
h = wordcloud(words, sizes, 'Title', 'Greek letters');
ax = findall(f, 'Type', 'axes');
asserts.isapprox(ax(1).YLim, [-198 198], 1e-12);
asserts.isapprox(ax(1).Position(4), 399.5 / 420, 1e-12);
t = findall(f, 'Type', 'text');
names = arrayfun(@(x) char(x.String), t, 'UniformOutput', false);
titleText = t(strcmp(names, 'Greek letters'));
asserts.isapprox(titleText.Position, [0 200.18 0.5], 1e-9);
asserts.isequal(titleText.FontSize, 11);
asserts.isequal(char(titleText.VerticalAlignment), 'bottom');
close(f);
%=============================================================================
function assert_packed(t, ax)
  % each word inside the axes limits; the glyphs of two words never meet
  boxes = reshape(cell2mat(get(t, {'Extent'})), [], 4);
  low = boxes(:, 2) + 0.2 * boxes(:, 4);
  high = boxes(:, 2) + 0.8 * boxes(:, 4);
  asserts.istrue(all(boxes(:, 1) >= ax.XLim(1) - 1 & boxes(:, 1) + boxes(:, 3) <= ax.XLim(2) + 1));
  asserts.istrue(all(low >= ax.YLim(1) - 1 & high <= ax.YLim(2) + 1));
  for i = 1:numel(t)
    for j = i + 1:numel(t)
      apart = boxes(i, 1) + boxes(i, 3) <= boxes(j, 1) || boxes(j, 1) + boxes(j, 3) <= boxes(i, 1) ...
        || high(i) <= low(j) || high(j) <= low(i);
      asserts.istrue(apart);
    end
  end
end
%=============================================================================
