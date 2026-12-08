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
% The words above half of the size range take the highlight color (five at
% most) and the font scale spans every word, even the hidden ones.
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
h = wordcloud({'aa', 'bb', 'cc', 'dd', 'ee', 'ff'}, [6 5 4 3 2 1]);
t = findall(f, 'Type', 'text');
names = arrayfun(@(x) char(x.String), t, 'UniformOutput', false);
fontOf = @(w) t(strcmp(names, w)).FontSize;
colorOf = @(w) t(strcmp(names, w)).Color;
highlight = validatecolor(h.HighlightColor);
% in pixels: 0.1562 of the 557-pixel layout width, the smallest 0.092 of it
asserts.isequal(fontOf('aa'), 87);
asserts.isequal(fontOf('ff'), 8);
% SizePower 0.5: sqrt sizes mapped to [0 1]; dd is just above one half
asserts.isapprox(colorOf('dd'), highlight, 1e-6);
asserts.isfalse(isequal(colorOf('ee'), highlight));
cc = fontOf('cc');
bb = fontOf('bb');
% hiding words keeps the size of the shown ones
h.MaxDisplayWords = 3;
t = findall(f, 'Type', 'text');
names = arrayfun(@(x) char(x.String), t, 'UniformOutput', false);
fontOf = @(w) t(strcmp(names, w)).FontSize;
colorOf = @(w) t(strcmp(names, w)).Color;
asserts.isequal(numel(t), 3);
asserts.isapprox(fontOf('cc'), cc, 1e-6);
asserts.isapprox(fontOf('bb'), bb, 1e-6);
% among three shown words, two are above one half of their range
asserts.isapprox(colorOf('bb'), highlight, 1e-6);
asserts.isfalse(isequal(colorOf('cc'), highlight));
close(f);
%=============================================================================
f = figure('Visible', 'off');
h = wordcloud({'aa', 'bb', 'cc'}, [3 2 1]);
ax = findall(f, 'Type', 'axes');
h.Box = 'on';
asserts.isequal(char(ax(1).Visible), 'on');
asserts.isequal(char(ax(1).Box), 'on');
asserts.isequal(ax(1).XTick, []);
close(f);
%=============================================================================
% the k-th word moves toward mid gray by (k - 1) / 99
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
h = wordcloud({'aa', 'bb', 'cc', 'dd', 'ee', 'ff', 'gg', 'hh'}, [8 7 6 5 4 3 2 1], 'Color', [1 0 0]);
t = findall(f, 'Type', 'text');
names = arrayfun(@(x) char(x.String), t, 'UniformOutput', false);
colorOf = @(w) t(strcmp(names, w)).Color;
asserts.isapprox(colorOf('hh'), [1 0 0] + 7 / 99 * ([0.5 0.5 0.5] - [1 0 0]), 1e-4);
asserts.isapprox(colorOf('gg'), [1 0 0] + 6 / 99 * ([0.5 0.5 0.5] - [1 0 0]), 1e-4);
% words of one size: only the first takes the highlight color
h.SizeData = ones(1, 8);
t = findall(f, 'Type', 'text');
colors = reshape(cell2mat(get(t, {'Color'})), [], 3);
highlight = validatecolor(h.HighlightColor);
asserts.isequal(sum(all(abs(colors - highlight) < 1e-4, 2)), 1);
fontSizes = [t.FontSize];
asserts.isequal(numel(unique(fontSizes)), 1);
close(f);
%=============================================================================
% a rectangle keeps its smallest word at 0.149 of the largest
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
h = wordcloud({'aa', 'bb', 'cc', 'dd', 'ee', 'ff'}, [6 5 4 3 2 1], 'Shape', 'rectangle');
t = findall(f, 'Type', 'text');
fontSizes = sort([t.FontSize], 'descend');
asserts.isequal(fontSizes(end), round(0.149 * fontSizes(1)));
close(f);
%=============================================================================
