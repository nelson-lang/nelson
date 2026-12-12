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
% A large line with sorted x, a manual x range and automatic y limits: the y limits
% follow the visible part (NaN gaps bridged) and new data, while panning.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
x = linspace(0, 10, 20000);
h = plot(ax, x, x .^ 2);
xlim(ax, [2 3]);
drawnow();
assert_isequal(ax.YLim, [4 10]);
xlim(ax, [7.5 8]);
drawnow();
assert_isequal(ax.YLim, [56 65]);
%=============================================================================
y = x .^ 2;
y(x > 1.9 & x < 2.2) = NaN;
h.YData = y;
xlim(ax, [2 3]);
drawnow();
assert_isequal(ax.YLim, [4 10]);
h.YData = -x;
drawnow();
assert_isequal(ax.YLim, [-3 -2]);
%=============================================================================
h2 = plot(ax, 1:30000);
xlim(ax, [100 200]);
drawnow();
assert_isequal(ax.YLim, [100 200]);
h2.YData = 2 * (1:40000);
drawnow();
assert_isequal(ax.YLim, [200 400]);
assert_isequal(numel(h2.XData), 40000);
assert_isequal(h2.XData(end), 40000);
xlim(ax, 'auto');
drawnow();
assert_isequal([ax.XLim, ax.YLim], [0 40000 0 80000]);
delete(f);
%=============================================================================
