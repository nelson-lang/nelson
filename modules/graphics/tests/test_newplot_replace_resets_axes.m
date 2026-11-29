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
% A plot on an axes whose NextPlot is 'replace' resets every property of the axes but its
% Position and its Units; 'replacechildren' only replaces the children.
%=============================================================================
f = figure('Visible', 'off', 'Position', [50 50 560 420]);
ax = axes('Parent', f, 'Units', 'pixels', 'Position', [60 60 300 200], 'Tag', 't', 'UserData', 5, ...
  'FontSize', 8, 'XGrid', 'on', 'Color', [1 0 0], 'XLim', [0 5], 'TickDir', 'out', 'YDir', 'reverse', ...
  'XColor', [0 0 1], 'LineWidth', 2, 'YScale', 'log', 'FontWeight', 'bold');
title(ax, 'T');
xlabel(ax, 'X');
plot(ax, 1:3);
drawnow();
assert_isequal(ax.Units, 'pixels');
assert_isapprox(ax.Position, [60 60 300 200], 1e-9);
assert_isequal(ax.Tag, '');
assert_istrue(isempty(ax.UserData));
assert_isequal(ax.FontSize, 9.5);
assert_isequal(ax.FontSizeMode, 'auto');
assert_isequal(char(ax.XGrid), 'off');
assert_isequal(ax.Color, [1 1 1]);
assert_isequal(ax.XLimMode, 'auto');
assert_isequal(ax.TickDir, 'in');
assert_isequal(ax.YDir, 'normal');
assert_isapprox(ax.XColor, [0.129411764705882 0.129411764705882 0.129411764705882], 1e-9);
assert_isequal(ax.LineWidth, 0.5);
assert_isequal(ax.YScale, 'linear');
assert_isequal(ax.FontWeight, 'normal');
assert_isequal(ax.NextPlot, 'replace');
assert_istrue(isempty(ax.Title.String));
assert_istrue(isempty(ax.XLabel.String));
assert_isequal(numel(ax.Children), 1);
close(f);
%=============================================================================
f = figure('Visible', 'off', 'Position', [50 50 560 420]);
ax = axes('Parent', f, 'Tag', 't', 'FontSize', 8, 'XGrid', 'on', 'NextPlot', 'replacechildren');
title(ax, 'T');
line(ax, [1 2], [1 2]);
plot(ax, 1:3);
drawnow();
assert_isequal(ax.Tag, 't');
assert_isequal(ax.FontSize, 8);
assert_isequal(char(ax.XGrid), 'on');
assert_isequal(ax.Title.String, 'T');
assert_isequal(numel(ax.Children), 1);
close(f);
%=============================================================================
% 'replaceall' is a value of NextPlot
f = figure('Visible', 'off');
ax = axes('Parent', f, 'Tag', 't', 'NextPlot', 'replaceall');
plot(ax, 1:3);
assert_isequal(ax.Tag, '');
assert_isequal(ax.NextPlot, 'replace');
close(f);
%=============================================================================
% reset keeps the place of the axes and its children, and clears its title
f = figure('Visible', 'off', 'Position', [50 50 560 420]);
ax = axes('Parent', f, 'Units', 'pixels', 'Position', [60 60 300 200], 'XGrid', 'on');
title(ax, 'T');
line(ax, [1 2], [1 2]);
reset(ax);
assert_isequal(ax.Units, 'pixels');
assert_isapprox(ax.Position, [60 60 300 200], 1e-9);
assert_isequal(char(ax.XGrid), 'off');
assert_istrue(isempty(ax.Title.String));
assert_isequal(numel(ax.Children), 1);
close(f);
%=============================================================================
% an axes placed by its outer box keeps it
f = figure('Visible', 'off', 'Position', [50 50 560 420]);
ax = axes('Parent', f, 'OuterPosition', [0 0 0.5 0.5]);
plot(ax, 1:3);
drawnow();
assert_isapprox(ax.OuterPosition, [0 0 0.5 0.5], 1e-9);
assert_isequal(ax.PositionConstraint, 'outerposition');
close(f);
%=============================================================================
% a value given when the axes is created has a manual mode
f = figure('Visible', 'off');
ax = axes('Parent', f, 'TickDir', 'out');
drawnow();
assert_isequal(ax.TickDirMode, 'manual');
assert_isequal(ax.TickDir, 'out');
close(f);
