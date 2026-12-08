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
% errorbar and quiver number their series like plot: every series takes the next
% index, a color or a line style given by the caller leaves its mode 'manual', and a
% series in 'auto' follows a new ColorOrder.
%=============================================================================
f = figure('Visible', 'off');
ax = axes(f);
order = get(groot, 'DefaultAxesColorOrder');
h1 = errorbar(ax, 1:3, 1:3, [0.1 0.1 0.1]);
assert_isequal(h1.ColorMode, 'auto');
assert_isequal(h1.LineStyleMode, 'auto');
assert_isequal(h1.SeriesIndex, 1);
assert_isapprox(h1.Color, order(1, :), 1e-12);
hold(ax, 'on');
h2 = errorbar(ax, 1:3, 2:4, [0.1 0.1 0.1]);
assert_isequal(h2.SeriesIndex, 2);
assert_isapprox(h2.Color, order(2, :), 1e-12);
h3 = errorbar(ax, 1:3, 2:4, [0.1 0.1 0.1], 'r');
assert_isequal(h3.ColorMode, 'manual');
assert_isequal(h3.SeriesIndex, 3);
h4 = errorbar(ax, 1:3, 2:4, [0.1 0.1 0.1], '--');
assert_isequal(h4.ColorMode, 'auto');
assert_isequal(h4.LineStyleMode, 'manual');
assert_isequal(h4.SeriesIndex, 4);
ax.ColorOrder = [1 0 0; 0 1 0; 0 0 1];
assert_isequal(h1.Color, [1 0 0]);
assert_isequal(h2.Color, [0 1 0]);
assert_isequal(h3.Color, [1 0 0]);
assert_isequal(h4.Color, [1 0 0]);
h1.Color = [0 0 0];
assert_isequal(h1.ColorMode, 'manual');
%=============================================================================
cla(ax);
hold(ax, 'off');
q1 = quiver(ax, 1:3, 1:3, 1:3, 1:3);
assert_isequal(q1.ColorMode, 'auto');
assert_isequal(q1.SeriesIndex, 1);
hold(ax, 'on');
q2 = quiver(ax, 1:3, 1:3, 1:3, 1:3, 'r');
assert_isequal(q2.ColorMode, 'manual');
assert_isequal(q2.SeriesIndex, 2);
q3 = quiver(ax, 1:3, 1:3, 1:3, 1:3);
assert_isequal(q3.SeriesIndex, 3);
% the plot started anew with the default color order
assert_isapprox(q3.Color, order(3, :), 1e-12);
q1.Color = [0 0 0];
assert_isequal(q1.ColorMode, 'manual');
%=============================================================================
cla(ax);
e = errorbar(ax, [1:3; 2:4]', [1:3; 2:4]', ones(3, 2));
assert_isequal([e.SeriesIndex], [1 2]);
close(f);
%=============================================================================
