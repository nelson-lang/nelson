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
skip_if_screen_scaled();
% Automatic limits are chosen for the plot box as it is before its decorations shrink it;
% the ticks are those that fit the plot box as it is shown.
%=============================================================================
f = figure('Visible', 'off', 'Position', [50 50 420 300]);
ax = axes('Parent', f);
plot(ax, [0 1], [0 1.67]);
drawnow();
assert_isapprox(ax.YLim, [0 1.8], 1e-12);
assert_isapprox(ax.YTick, 0:0.2:1.8, 1e-9);
close(f);
%=============================================================================
f = figure('Visible', 'off', 'Position', [50 50 420 300]);
ax = axes('Parent', f);
plot(ax, [0 1], [0 1.67]);
title(ax, {'a', 'b', 'c'});
drawnow();
assert_isapprox(ax.YLim, [0 1.8], 1e-12);
assert_isapprox(ax.YTick, 0:0.5:1.5, 1e-9);
close(f);
%=============================================================================
f = figure('Visible', 'off', 'Position', [50 50 420 300]);
ax = axes('Parent', f);
plot(ax, [0 1], [0 1.67]);
xlabel(ax, {'a', 'b'});
drawnow();
assert_isapprox(ax.YLim, [0 1.8], 1e-12);
assert_isapprox(ax.YTick, 0:0.2:1.6, 1e-9);
close(f);
