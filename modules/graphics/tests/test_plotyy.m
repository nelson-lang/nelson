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
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
x = 1:10;
[ax, h1, h2] = plotyy(x, x * 1.1, x, 0.3 * x);
asserts.isequal(numel(ax), 2);
asserts.isequal(h1.Type, 'line');
asserts.isequal(h2.Parent, ax(2));
asserts.isequal(ax(1).YAxisLocation, 'left');
asserts.isequal(ax(2).YAxisLocation, 'right');
asserts.isequal(ax(2).Color, 'none');
asserts.isequal(char(ax(1).Box), 'on');
asserts.isequal(char(ax(2).Box), 'off');
asserts.isequal(char(ax(2).HitTest), 'off');
asserts.isequal(ax(1).Position, ax(2).Position);
% the right series follow the left ones in the color order
asserts.isequal(h1.Color, ax(1).ColorOrder(1, :));
asserts.isequal(h2.Color, ax(1).ColorOrder(2, :));
asserts.isequal(ax(1).YColor, h1.Color);
asserts.isequal(ax(2).YColor, h2.Color);
asserts.isequal([ax(1).ColorOrderIndex, ax(2).ColorOrderIndex], [2 2]);
% both sides share the x range and the number of tick intervals
asserts.isequal(ax(1).XLim, [1 10]);
asserts.isequal(ax(2).XLim, [1 10]);
asserts.isequal(ax(1).YLim, [0 12]);
asserts.isequal(ax(1).YTick, 0:2:12);
asserts.isapprox(ax(2).YLim, [0 3], 1e-12);
asserts.isapprox(ax(2).YTick, 0:0.5:3, 1e-12);
asserts.isequal(char(ax(1).YLimMode), 'manual');
% the left axes is current, the right one stays on top
asserts.isequal(gca(), ax(1));
asserts.isequal(f.Children(1), ax(2));
% moving the left axes moves the right one
ax(1).Position = [0.2 0.2 0.5 0.5];
asserts.isequal(ax(2).Position, [0.2 0.2 0.5 0.5]);
%=============================================================================
clf(f);
ax = plotyy(1:10, (0:9) * 3, 1:10, (0:9) / 90);
asserts.isequal(ax(1).YTick, [0 20 40]);
asserts.isapprox(ax(2).YTick, [0 0.05 0.1], 1e-12);
clf(f);
ax = plotyy(1:10, -5 + (0:9), 1:10, 2 + (0:9) / 4);
asserts.isequal(ax(1).YTick, -6:2:4);
asserts.isapprox(ax(2).YTick, 2:0.5:4.5, 1e-12);
%=============================================================================
% matrices, other plot functions
clf(f);
y = (1:10)';
[ax, h1, h2] = plotyy(1:10, [y, y / 2], 1:10, [-y, -y / 2]);
asserts.isequal(numel(h1), 2);
asserts.isequal(h2(1).Color, ax(1).ColorOrder(3, :));
asserts.isequal(h2(2).Color, ax(1).ColorOrder(4, :));
asserts.isapprox(ax(1).YColor, [33 33 33] / 255, 1e-12);
clf(f);
[ax, h1, h2] = plotyy(1:5, 1:5, 1:5, (1:5) .^ 2, 'bar', 'plot');
asserts.isequal(h1.Type, 'bar');
asserts.isequal(h2.Type, 'line');
clf(f);
[ax, h1, h2] = plotyy(1:5, 1:5, 1:5, (1:5) .^ 2, @stem);
asserts.isequal([h1.Type, '/', h2.Type], 'stem/stem');
clf(f);
[ax, h1] = plotyy(1:5, 1:5, 1:5, 1:5, @(a, b) plot(a, b, 'r--'));
asserts.isequal(h1.Color, [1 0 0]);
asserts.isequal(h1.LineStyle, '--');
clf(f);
ax = plotyy(1:5, 1:5, 1:5, 10 .^ (1:5), 'plot', 'semilogy');
asserts.isequal(ax(2).YScale, 'log');
clf(f);
a0 = axes(f);
ax = plotyy(a0, 1:5, 1:5, 1:5, 5:-1:1);
asserts.isequal(ax(1), a0);
asserts.isequal(numel(f.Children), 2);
%=============================================================================
assert_checkerror('plotyy(1:3, 1:3)', 'Not enough input arguments.', 'Nelson:plotyy:notEnoughInputs');
assert_checkerror('plotyy(1:3, 1:3, 1:3, 1:3, ''nofun'')', 'Undefined function ''nofun''.', 'Nelson:plotyy:undefinedFunction');
msg = 'Plot functions must be names or function handles.';
assert_checkerror('plotyy(1:3, 1:3, 1:3, 1:3, 3)', msg, 'Nelson:plotyy:invalidFunction');
close(f);
%=============================================================================
