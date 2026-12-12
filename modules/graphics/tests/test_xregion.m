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
% xregion / yregion: shaded bands over the whole axes between two values
f = figure('Visible', 'off');
ax = axes(f);
plot(ax, 1:10);
r = xregion(ax, 2, 4);
assert_isequal(r.Type, 'constantregion');
assert_isequal(class(r), 'nelson.graphics.chart.decoration.ConstantRegion');
assert_isequal(r.Value, [2 4]);
assert_isequal(r.InterceptAxis, 'x');
assert_isequal(r.LineWidth, 0.5);
assert_isequal(r.EdgeColor, 'none');
assert_isequal(r.EdgeAlpha, 1);
assert_isequal(r.LineStyle, '-');
assert_isapprox(r.FaceColor, [125 125 125] / 255, 1e-12);
assert_isequal(r.FaceAlpha, 0.3);
assert_isequal(r.Layer, 'bottom');
assert_isequal(r.FaceColorMode, 'auto');
assert_isequal(r.SeriesIndex, 'none');
assert_isequal(r.DisplayName, '');
assert_isequal(r.Parent, ax);
% the band leaves the axes as they were, it is added to them
assert_isequal(ax.XLim, [1 10]);
assert_isequal(ax.YLim, [1 10]);
assert_isequal(numel(ax.Children), 2);
%=============================================================================
% several bands: pairs of vectors, or the columns of a 2-row matrix
r2 = xregion(ax, [1 5 7], [2 6 8]);
assert_isequal(size(r2), [3 1]);
assert_isequal(r2(3).Value, [7 8]);
r4 = xregion(ax, [0 1; 3 4]);
assert_isequal(size(r4), [2 1]);
assert_isequal(r4(2).Value, [1 4]);
r5 = xregion(ax, [5 6]);
assert_isequal(r5.Value, [5 6]);
% properties, and yregion
r3 = yregion(ax, 3, 5, 'FaceColor', 'r', 'FaceAlpha', 0.5, 'DisplayName', 'band');
assert_isequal(r3.InterceptAxis, 'y');
assert_isequal(r3.FaceColor, [1 0 0]);
assert_isequal(r3.FaceColorMode, 'manual');
assert_isequal(r3.FaceAlpha, 0.5);
assert_isequal(r3.Value, [3 5]);
assert_isequal(r3.DisplayName, 'band');
% a band of the current axes, without hold, keeps the other children
n = numel(ax.Children);
set(groot, 'CurrentFigure', f);
xregion(2, 3);
assert_isequal(numel(ax.Children), n + 1);
%=============================================================================
% automatic limits take the band on its own axis only
ax3 = axes(figure('Visible', 'off'));
xregion(ax3, 2, 4);
assert_isequal(ax3.XLim, [2 4]);
assert_isequal(ax3.YLim, [0 1]);
ax4 = axes(figure('Visible', 'off'));
yregion(ax4, -3, 5);
assert_isequal(ax4.YLim, [-3 5]);
%=============================================================================
% the bands are listed in the legend
ax5 = axes(figure('Visible', 'off'));
plot(ax5, 1:10);
xregion(ax5, 2, 4, 'DisplayName', 'zone');
lg = legend(ax5);
assert_isequal(numel(lg.String), 2);
assert_isequal(lg.String{2}, 'zone');
%=============================================================================
assert_checkerror('xregion(ax, 1)', 'Minimum and maximum values expected.', 'Nelson:graphics:regionTooFewInputs');
assert_checkerror('xregion(ax, [1 2], 3)', 'Vectors must have the same length.', 'Nelson:graphics:regionUnevenVectors');
msg = 'Invalid parameter/value pair arguments.';
assert_checkerror('xregion(ax, 1, 2, ''FaceAlpha'')', msg, 'Nelson:graphics:invalidNameValueArguments');
close all
%=============================================================================
