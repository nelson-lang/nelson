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
% One label per input source: its variable name, else its class.
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
M = magic(4);
s = stackedplot(M);
asserts.isequal(s.LegendLabels, {'M'});
s = stackedplot(magic(4));
asserts.isequal(s.LegendLabels, {'double'});
s = stackedplot(f, M);
asserts.isequal(s.LegendLabels, {'M'});
T = array2table(magic(3));
T2 = array2table(magic(3));
s = stackedplot(T, T2);
asserts.isequal(s.LegendLabels, {'T', 'T2'});
s = stackedplot({T, T2});
asserts.isequal(s.LegendLabels, {'table 1', 'table 2'});
close(f);
%=============================================================================
% The chart replaces the current axes of the current figure.
f = figure('Visible', 'off');
ax = axes(f);
s = stackedplot(magic(4));
asserts.isequal(s.Parent, f);
asserts.isfalse(isgraphics(ax));
close(f);
%=============================================================================
% A single chart legend above the first panel; the panels share the rest.
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
s = stackedplot(magic(4));
fullTop = s.Children(1).Position(2) + s.Children(1).Position(4);
asserts.isapprox(fullTop, 0.925, 1e-6);
s.LegendVisible = 'on';
lgd = findobj(f, 'Type', 'legend');
asserts.isequal(numel(lgd), 1);
asserts.isequal(lgd.String, {'double'});
asserts.isequal(char(lgd.Orientation), 'horizontal');
legendTop = lgd.Position(2) + lgd.Position(4);
asserts.isapprox(legendTop, 0.925, 1e-6);
p1 = s.Children(1).Position;
p4 = s.Children(4).Position;
% the reference puts the first panel top at 0.8393 and keeps the bottom edge
asserts.isapprox(p1(2) + p1(4), 0.8393, 2e-3);
asserts.isapprox(p4(2), 0.11, 1e-6);
asserts.isapprox(p1(4), 0.1683, 2e-3);
% the legend squares are no series of the first panel
s.Color = [1 0 0];
lines = findobj(s.Children(1), 'Type', 'line', '-not', 'Tag', 'StackedplotLegendToken');
asserts.isequal(lines(1).Color, [1 0 0]);
s.LegendVisible = 'off';
asserts.istrue(isempty(findobj(f, 'Type', 'legend')));
p1 = s.Children(1).Position;
asserts.isapprox(p1(2) + p1(4), 0.925, 1e-6);
close(f);
%=============================================================================
