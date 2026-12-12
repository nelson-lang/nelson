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
%=============================================================================
% the name-value form takes no place in the color cycle
f = figure('Visible', 'off');
ax = axes(f);
hold(ax, 'on');
h1 = line(ax, [0 1], [0 1]);
h2 = line(ax, 'XData', [0 1], 'YData', [1 0]);
h3 = plot(ax, 1:3);
asserts.isequal(h1.SeriesIndex, 1);
asserts.isequal(h2.SeriesIndex, 'none');
asserts.isequal(h3.SeriesIndex, 2);
asserts.isapprox(h2.Color, [33 33 33] / 255, 1e-12);
asserts.isequal(h3.Color, ax.ColorOrder(2, :));
%=============================================================================
clf(f);
ax = axes(f);
h = line(ax, 'XData', [0 1], 'YData', [1 0]);
asserts.isequal(h.SeriesIndex, 'none');
asserts.isequal(ax.ColorOrderIndex, 1);
h = line('Parent', ax, 'Color', [1 0 0], 'XData', 1, 'YData', 1);
asserts.isequal(h.Color, [1 0 0]);
asserts.isequal(h.SeriesIndex, 'none');
asserts.isequal(ax.ColorOrderIndex, 1);
h = line();
asserts.isequal(h.SeriesIndex, 'none');
%=============================================================================
% a series index given by the caller keeps its own color
clf(f);
ax = axes(f);
h = line(ax, 'XData', [0 1], 'YData', [1 0], 'SeriesIndex', 2);
asserts.isequal(h.SeriesIndex, 2);
asserts.isequal(h.Color, ax.ColorOrder(2, :));
%=============================================================================
% comet moves the cycle on by its three colors
clf(f);
ax = axes(f);
comet(ax, 0:0.25:2, sin(0:0.25:2), 0.25);
asserts.isequal(ax.ColorOrderIndex, 4);
close(f);
%=============================================================================
