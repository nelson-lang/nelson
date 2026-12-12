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
% A surface is picked cell by cell: a hole of NaN cells inside its XData/YData
% rectangle is not the surface, the click falls back to the axes.
f = figure('Visible', 'off');
ax = axes(f, 'Position', [0.1 0.1 0.8 0.8]);
Z = zeros(11);
Z(:, 1:6) = NaN;
s = surface(ax, 0:10, 0:10, Z);
ax.XLim = [0 10];
ax.YLim = [0 10];
drawnow();
% figure pixels of the data point (x, 5)
figurePixels = getpixelposition(f);
toPixels = @(x) [figurePixels(3) * (0.1 + 0.8 * x / 10), figurePixels(4) * 0.5];
nelson.graphics.internal.figureMouseEvent(f, 'press', toPixels(8), 'web');
assert_isequal(f.CurrentObject, s);
nelson.graphics.internal.figureMouseEvent(f, 'press', toPixels(2.5), 'web');
assert_isequal(f.CurrentObject, ax);
close(f);
%=============================================================================
