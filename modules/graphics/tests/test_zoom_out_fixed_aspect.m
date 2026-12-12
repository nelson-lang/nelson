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
% After axis equal, zooming back out stops at the limits the axes take with an
% automatic data aspect ratio, not at the widened limits shown first.
f = figure('Visible', 'off', 'Position', [338 144 859 517]);
ax = axes(f);
plot(ax, 0:10, 0:10);
axis(ax, 'equal');
drawnow();
assert_isapprox([ax.XLim, ax.YLim], [-2.89981 12.8998 0 10], 1e-4);
zoom(ax, 2);
assert_isapprox([ax.XLim, ax.YLim], [1.05009 8.94991 2.5 7.5], 1e-4);
zoom(ax, 0.5);
assert_isequal([ax.XLim, ax.YLim], [0 10 0 10]);
assert_isapprox(ax.PlotBoxAspectRatio, [5 5 1], 1e-4);
zoom(ax, 0.5);
assert_isequal([ax.XLim, ax.YLim], [0 10 0 10]);
zoom(ax, 'out');
assert_isapprox([ax.XLim, ax.YLim], [-2.89981 12.8998 0 10], 1e-4);
assert_isequal(ax.XLimMode, 'auto');
close(f);
%=============================================================================
% Each end stops on its own: Y reaches its bound one zoom later than X.
f = figure('Visible', 'off', 'Position', [338 144 859 517]);
ax = axes(f);
plot(ax, 0.3:0.1:9.7, 0.3:0.1:9.7);
axis(ax, 'equal');
zoom(ax, 2);
zoom(ax, 0.5);
assert_isapprox([ax.XLim, ax.YLim], [0 10 0.3 9.7], 1e-10);
zoom(ax, 0.5);
assert_isequal([ax.XLim, ax.YLim], [0 10 0 10]);
close(f);
%=============================================================================
% Shorter Y data: the bound is [0 10] x [0 5].
f = figure('Visible', 'off', 'Position', [338 144 859 517]);
ax = axes(f);
plot(ax, 0:10, (0:10) / 2);
axis(ax, 'equal');
zoom(ax, 2);
zoom(ax, 0.5);
assert_isequal([ax.XLim, ax.YLim], [0 10 0 5]);
assert_isapprox(ax.PlotBoxAspectRatio, [5 2.5 1], 1e-4);
close(f);
%=============================================================================
% Limits set tight by hand stay the bound under a fixed ratio.
f = figure('Visible', 'off', 'Position', [338 144 859 517]);
ax = axes(f);
plot(ax, 0.3:0.1:9.7, 0.3:0.1:9.7);
ax.XLimitMethod = 'tight';
ax.YLimitMethod = 'tight';
daspect(ax, [1 1 1]);
zoom(ax, 2);
zoom(ax, 0.5);
zoom(ax, 0.5);
assert_isapprox([ax.XLim, ax.YLim], [0.3 9.7 0.3 9.7], 1e-10);
close(f);
%=============================================================================
% Working out the bound leaves the axes as they were and reports no extra
% limit change: one event when zooming in, one when zooming out.
f = figure('Visible', 'off', 'Position', [338 144 859 517]);
ax = axes(f);
plot(ax, 0:10, 0:10);
axis(ax, 'equal');
drawnow();
before = {ax.XLim, ax.YLim, ax.ZLim, ax.DataAspectRatio, ax.DataAspectRatioMode, ...
          ax.PlotBoxAspectRatio, ax.PlotBoxAspectRatioMode, ax.XLimMode};
[~, bound] = nelson.graphics.internal.webFigureReference(ax, false);
assert_isequal(bound(1:4), [0 10 0 10]);
after = {ax.XLim, ax.YLim, ax.ZLim, ax.DataAspectRatio, ax.DataAspectRatioMode, ...
         ax.PlotBoxAspectRatio, ax.PlotBoxAspectRatioMode, ax.XLimMode};
assert_isequal(after, before);
close(f);
f = figure('Visible', 'off', 'Position', [338 144 859 517]);
ax = axes(f);
plot(ax, 0:10, 0:10);
axis(ax, 'equal');
drawnow();
setappdata(f, 'limitsChanged', 0);
ax.XAxis.LimitsChangedFcn = @(src, evt) setappdata(f, 'limitsChanged', getappdata(f, 'limitsChanged') + 1);
zoom(ax, 2);
drawnow();
zoom(ax, 0.5);
drawnow();
assert_isequal(getappdata(f, 'limitsChanged'), 2);
close(f);
%=============================================================================
