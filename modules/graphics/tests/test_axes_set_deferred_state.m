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
% An axes edit that moves no box only flags the axes: every read afterwards,
% from the axes, its rulers or its labels, sees the state computed from it.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
plot(ax, 1:100, sin((1:100) / 10));
xlabel(ax, 'x');
drawnow;
%=============================================================================
set(ax, 'XLim', [0 50]);
assert_isequal(ax.XLimMode, 'manual');
assert_isequal(ax.XAxis.Limits, [0 50]);
assert_isequal(ax.XAxis.TickValues, ax.XTick);
assert_istrue(max(ax.XTick) <= 50);
%=============================================================================
r = ax.YAxis;
ax.YLim = [-2 2];
assert_isequal(r.Limits, [-2 2]);
assert_isequal(r.LimitsMode, 'manual');
%=============================================================================
lbl = ax.XLabel;
positionBefore = ax.Position;
set(ax, 'FontSize', 24);
assert_isequal(lbl.FontSize, 24 * ax.LabelFontSizeMultiplier);
positionAfter = ax.Position;
assert_istrue(positionAfter(4) < positionBefore(4));
%=============================================================================
set(ax, 'XGrid', 'on', 'Color', [0.9 0.9 0.9]);
assert_istrue(ax.XGrid == 'on');
assert_isequal(ax.Color, [0.9 0.9 0.9]);
%=============================================================================
% the state read after a deferred edit is the state a draw computes
ticks = ax.XTick;
position = ax.Position;
drawnow;
assert_isequal(ax.XTick, ticks);
assert_isequal(ax.Position, position);
%=============================================================================
s = get(ax.XAxis);
assert_isequal(s.Limits, [0 50]);
%=============================================================================
% removing the children only flags the axes too
set(ax, 'Children', gobjects(0));
assert_istrue(isempty(ax.Children));
assert_isequal(ax.XLimMode, 'manual');
%=============================================================================
% reset gives new title, labels and secondary labels; a title read right after is a live one
title(ax, 'avant');
secondary = ax.XAxis.SecondaryLabel;
oldTitle = ax.Title;
cla(ax, 'reset');
assert_isfalse(isvalid(oldTitle));
assert_isfalse(isvalid(secondary));
assert_istrue(isvalid(ax.Title));
assert_isequal(ax.Title.String, '');
assert_istrue(isvalid(ax.XAxis.SecondaryLabel));
assert_isequal(ax.XAxis.SecondaryLabel.String, '');
%=============================================================================
% plot after plot replaces the line and gives the axes its new limits
plot(ax, 1:5);
plot(ax, 1:20);
assert_isequal(numel(ax.Children), 1);
assert_isequal(ax.XLim, [0 20]);
%=============================================================================
% reading a uicontrol leaves the axes waiting; drawing the figure brings it up to date
u = uicontrol(f, 'Style', 'popupmenu', 'String', {'a', 'b'});
plot(ax, 1:30);
assert_isequal(u.Value, 1);
frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
assert_isequal(ax.XLim, [0 30]);
close(f);
%=============================================================================
% a surface with a numeric FaceAlpha is opaque whatever its transparency data
f = figure('Visible', 'off');
[X, Y] = meshgrid(1:6, 1:5);
checker = double(mod(floor((0:7)' / 2) + floor((0:9) / 2), 2));
surf(X, Y, X + Y, 'FaceColor', 'texturemap', 'CData', checker, 'EdgeColor', 'none');
assert_isequal(gca().ALim, [0 2]);
bytes = nelson.graphics.internal.webFigureFrame(f, true);
headerLength = double(typecast(bytes(5:8), 'uint32'));
grid = jsondecode(char(bytes(9:8 + headerLength))).surfaceGrids;
first = 8 + headerLength + grid.texture.bin(1) + 1;
pixels = reshape(bytes(first:first + grid.texture.bin(2) - 1), 4, 10, 8);
assert_istrue(all(pixels(4, :, :) == 255, 'all'));
close(f);
%=============================================================================
