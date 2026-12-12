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
ax = axes(f);
title(ax, 'T');
xlabel(ax, 'X');
t = text(ax, 1, 1, 'a');
u = uicontrol(f, 'Style', 'text', 'String', 'u');
l = legend(ax, 'a');
assert_isequal(ax.FontSize, 10);
% an absolute size, in points or pixels
fontsize(f, 14, 'points');
assert_isequal([ax.FontSize, t.FontSize, u.FontSize, l.FontSize, ax.XLabel.FontSize], [14 14 14 14 14]);
assert_isequal(ax.FontSizeMode, 'manual');
assert_isequal(ax.XLabel.FontSizeMode, 'manual');
% increase: 10 percent, half points under 10, whole points above
fontsize(f, 'increase');
assert_isequal([ax.FontSize, t.FontSize, ax.XLabel.FontSize], [15 15 15]);
fontsize(f, 'decrease');
assert_isequal([ax.FontSize, t.FontSize], [14 14]);
% default: the sizes of a new figure, back in auto mode
fontsize(f, 'default');
assert_isequal([ax.FontSize, t.FontSize, u.FontSize], [10 10 8]);
assert_isapprox(ax.Title.FontSize, 11, 1e-12);
assert_isequal(ax.Title.FontSizeMode, 'auto');
% a title or label that follows its axes is scaled with it
fontsize(f, 'increase');
assert_isequal(ax.FontSize, 11);
assert_isapprox(ax.Title.FontSize, 12.1, 1e-12);
assert_isequal(ax.Title.FontSizeMode, 'auto');
fontsize(f, scale = 2);
assert_isequal(ax.FontSize, 22);
fontsize(f, 'scale', 0.5);
assert_isequal(ax.FontSize, 11);
% pixels: the units of the objects change, a colorbar or legend keeps points
fontsize(f, 13.3, 'points');
fontsize(f, 13.3, 'pixels');
assert_isequal(ax.FontUnits, 'pixels');
assert_isapprox(ax.FontSize, 13.3, 1e-12);
assert_isequal(l.FontUnits, 'points');
close(f);
%=============================================================================
% the rounding of increase and decrease
f = figure('Visible', 'off');
ax = axes(f, 'Visible', 'off');
sizes = [4 7.5 8.1 9.9 15 72];
h = arrayfun(@(s) text(ax, 0, 0, 'a', 'FontSize', s), sizes);
fontsize(f, 'increase');
assert_isequal(arrayfun(@(x) x.FontSize, h), [4.5 8.5 9 11 17 79]);
fontsize(f, 'decrease');
assert_isequal(arrayfun(@(x) x.FontSize, h), [4 7.5 8 10 15 72]);
close(f);
%=============================================================================
% only the objects given, with the current figure by default
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax1 = subplot(2, 1, 1);
ax2 = subplot(2, 1, 2);
fontsize(ax1, 30, 'points');
assert_isequal([ax1.FontSize, ax2.FontSize], [30 9]);
fontsize(12, 'points');
assert_isequal([ax1.FontSize, ax2.FontSize], [12 12]);
close(f);
%=============================================================================
% a figure title back in auto mode takes its size from the figure at once
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
sg = sgtitle(f, 'SG');
fontsize(f, 14, 'points');
assert_isequal(sg.FontSize, 14);
assert_isequal(sg.FontSizeMode, 'manual');
fontsize(f, 'default');
assert_isequal(sg.FontSize, 13);
assert_isequal(sg.FontSizeMode, 'auto');
close(f);
%=============================================================================
f = figure('Visible', 'off');
assert_checkerror('fontsize(f, -1, ''points'')', 'Value must be positive.', 'Nelson:fontsize:invalidSize');
assert_checkerror('fontsize(f, 12)', 'Specify font size units.', 'Nelson:fontsize:missingUnits');
msg = 'Units must be ''points'' or ''pixels''.';
assert_checkerror('fontsize(f, 12, ''inches'')', msg, 'Nelson:fontsize:invalidUnits');
msg = 'Option must be one of the following: ''increase'', ''decrease'', ''default'', ''scale''.';
assert_checkerror('fontsize(f, ''bogus'')', msg, 'Nelson:fontsize:invalidOption');
msg = 'Scale factor must be a positive number.';
assert_checkerror('fontsize(f, ''scale'', -2)', msg, 'Nelson:fontsize:invalidScale');
close(f);
%=============================================================================
