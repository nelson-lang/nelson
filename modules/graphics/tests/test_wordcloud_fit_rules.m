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
% A color per word follows its word and leaves no word highlighted; only the
% 100 largest words count; the fonts shrink by steps of 1/1.1 until every word
% has a place; a word center stays in the oval, its box in the layout box.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
colors = [1 0 0; 0 0.8 0; 0 0 1; 1 0.6 0];
wordcloud(f, {'aa', 'bb', 'cc', 'dd'}, [1 4 2 3], 'Color', colors);
[t, names] = cloudTexts(f);
for k = 1:4
  word = repmat(char('a' + k - 1), 1, 2);
  asserts.isapprox(t(strcmp(names, word)).Color, colors(k, :), 1e-6);
end
clf(f);
wordcloud(f, {'aa', 'bb', 'cc', 'dd'}, [1 4 2 3], 'Color', colors, 'MaxDisplayWords', 2);
[t, names] = cloudTexts(f);
asserts.isequal(sort(names), {'bb'; 'dd'});
asserts.isapprox(t(strcmp(names, 'dd')).Color, colors(4, :), 1e-6);
close(f);
%=============================================================================
% 150 words: the 100 largest are shown, the font scale spans them only
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
n = 150;
words = arrayfun(@(k) sprintf('hd%03d', k), 1:n, 'UniformOutput', false);
wordcloud(f, words, n:-1:1, 'MaxDisplayWords', 200);
[t, names] = cloudTexts(f);
asserts.isequal(numel(t), 100);
asserts.istrue(all(ismember(names, words(1:100))));
fonts = [t.FontSize];
% a scale over the 150 words would keep the smallest near 0.59 of the largest
asserts.istrue(min(fonts) / max(fonts) < 0.15);
close(f);
%=============================================================================
% the largest font is 87 pixels at 560 x 420, shrunk by whole steps of 1/1.1
levels = round(max(0.1562 * 557, 0.199 * 417) ./ 1.1 .^ (0:20));
for count = [5 10 30 60 100]
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  words = arrayfun(@(k) sprintf('hd%03d', k), 1:count, 'UniformOutput', false);
  wordcloud(f, words, count:-1:1);
  [t, names] = cloudTexts(f);
  largest = t(strcmp(names, 'hd001')).FontSize;
  asserts.istrue(any(levels == largest));
  if count == 5
    asserts.isequal(largest, 87);
  end
  if count == 100
    asserts.istrue(largest < 87);
  end
  % word centers inside the oval, word boxes inside the layout box
  ax = findall(f, 'Type', 'axes');
  ax = ax(1);
  a = diff(ax.XLim) / 2;
  b = diff(ax.YLim) / 2;
  for k = 1:numel(t)
    e = t(k).Extent;
    cx = e(1) + e(3) / 2;
    cy = e(2) + e(4) / 2;
    asserts.istrue((cx / a)^2 + (cy / b)^2 <= 1.1);
    asserts.istrue(abs(t(k).Position(1)) + t(k).Extent(3) / 2 <= a + 1);
  end
  close(f);
end
%=============================================================================
% fewer words shown leave more room: the fonts may grow, never shrink
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
words = arrayfun(@(k) sprintf('hd%03d', k), 1:30, 'UniformOutput', false);
h = wordcloud(f, words, 30:-1:1);
[t, names] = cloudTexts(f);
allShown = t(strcmp(names, 'hd001')).FontSize;
clf(f);
h = wordcloud(f, words, 30:-1:1, 'MaxDisplayWords', 10);
[t, names] = cloudTexts(f);
asserts.isequal(numel(t), 10);
asserts.istrue(t(strcmp(names, 'hd001')).FontSize >= allShown);
close(f);
%=============================================================================
function [t, names] = cloudTexts(f)
  t = findall(f, 'Type', 'text');
  t = t(arrayfun(@(x) ~isempty(x.String), t));
  names = arrayfun(@(x) char(x.String), t, 'UniformOutput', false);
end
%=============================================================================
