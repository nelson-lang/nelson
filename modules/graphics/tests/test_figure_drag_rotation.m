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
% A left drag on a 3-D axes rotates its view with the convention of the figure
% page: right lowers the azimuth by half a degree per pixel, down raises the
% elevation by a degree per pixel. Pixels count from the bottom-left corner.
f = figure('Visible', 'off');
ax = axes(f, 'Position', [0.1 0.1 0.8 0.8]);
surf(ax, peaks(10));
view(ax, -37.5, 30);
drawnow();
figurePixels = getpixelposition(f);
center = figurePixels(3:4) / 2;
nelson.graphics.internal.figureMouseEvent(f, 'press', center, 'web');
nelson.graphics.internal.figureMouseEvent(f, 'motion', center + [20 0], 'web');
assert_isapprox(ax.View, [-47.5 30], 1e-10);
nelson.graphics.internal.figureMouseEvent(f, 'motion', center + [20 -10], 'web');
assert_isapprox(ax.View, [-47.5 40], 1e-10);
% the elevation stops at the pole
nelson.graphics.internal.figureMouseEvent(f, 'motion', center + [20 -200], 'web');
assert_isapprox(ax.View, [-47.5 90], 1e-10);
nelson.graphics.internal.figureMouseEvent(f, 'release', center + [20 -200], 'web');
% after the release a motion does not rotate
nelson.graphics.internal.figureMouseEvent(f, 'motion', center, 'web');
assert_isapprox(ax.View, [-47.5 90], 1e-10);
close(f);
%=============================================================================
% a 2-D axes does not rotate
f = figure('Visible', 'off');
ax = axes(f, 'Position', [0.1 0.1 0.8 0.8]);
plot(ax, 1:10);
drawnow();
figurePixels = getpixelposition(f);
center = figurePixels(3:4) / 2;
nelson.graphics.internal.figureMouseEvent(f, 'press', center, 'web');
nelson.graphics.internal.figureMouseEvent(f, 'motion', center + [20 -10], 'web');
nelson.graphics.internal.figureMouseEvent(f, 'release', center + [20 -10], 'web');
assert_isequal(ax.View, [0 90]);
close(f);
%=============================================================================
