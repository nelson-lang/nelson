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
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f);
hold(ax, 'on');
%=============================================================================
% plot numbers its series: colors cycle first, then the line styles
ax.LineStyleOrder = {'-', '--', ':'};
h = plot(ax, rand(5, 8));
assert_isequal([h.SeriesIndex], 1:8);
assert_isequal(h(1).ColorMode, 'auto');
assert_isequal(h(1).LineStyleMode, 'auto');
assert_isequal(h(8).LineStyle, '--');
%=============================================================================
% a new ColorOrder recolors and restyles the series left in auto mode
ax.ColorOrder = [1 0 0; 0 0 1];
assert_isequal(vertcat(h.Color), repmat([1 0 0; 0 0 1], 4, 1));
assert_isequal({h.LineStyle}, {'-', '-', '--', '--', ':', ':', '-', '-'});
ax.LineStyleOrder = {'-', ':'};
assert_isequal({h.LineStyle}, {'-', '-', ':', ':', '-', '-', ':', ':'});
%=============================================================================
% a color or a style set by the user stays
h(1).Color = [0 1 0];
assert_isequal(h(1).ColorMode, 'manual');
h(2).LineStyle = '-.';
assert_isequal(h(2).LineStyleMode, 'manual');
ax.ColorOrder = [0 0 0; 1 0 1];
assert_isequal(h(1).Color, [0 1 0]);
assert_isequal(h(2).LineStyle, '-.');
assert_isequal(h(3).Color, [0 0 0]);
assert_isequal(h(4).Color, [1 0 1]);
%=============================================================================
% a line spec or a Color given at creation is manual
p = plot(ax, 1:3, 'r--');
assert_isequal(p.ColorMode, 'manual');
assert_isequal(p.LineStyleMode, 'manual');
l = line(ax, 1:3, 1:3, 'Color', [0 1 1]);
assert_isequal(l.ColorMode, 'manual');
l2 = line(ax, 1:3, 1:3);
assert_isequal(l2.ColorMode, 'auto');
ax.ColorOrder = [0.5 0.5 0.5];
assert_isequal(p.Color, [1 0 0]);
assert_isequal(l.Color, [0 1 1]);
assert_isequal(l2.Color, [0.5 0.5 0.5]);
%=============================================================================
% the mode named with its value in one call wins
set(l, 'Color', [1 1 0], 'ColorMode', 'auto');
assert_isequal(l.ColorMode, 'auto');
%=============================================================================
% the rendered colors follow
delete(f);
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f);
plot(ax, [1 2; 3 4]);
before = nelson.graphics.internal.webDisplayList(f);
ax.ColorOrder = [1 0 0; 0 0 1];
after = nelson.graphics.internal.webDisplayList(f);
assert_isfalse(isequal(before, after));
assert_istrue(contains(after, 'rgba(255,0,0,1.000000)'));
assert_istrue(contains(after, 'rgba(0,0,255,1.000000)'));
delete(f);
%=============================================================================
