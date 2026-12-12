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
% Both ratios fixed: an axis whose data starts at zero keeps zero as its limit and
% its first tick, without the rounding error the centring leaves.
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
x = 0:0.1:2*pi;
plot(x, cos(x));
daspect([1 1 1]);
pbaspect([3 1 1]);
drawnow();
ax = gca();
asserts.isequal(ax.XLim(1), 0);
asserts.isapprox(ax.XLim(2), 6.2, 1e-12);
asserts.isequal(ax.XTick, 0:6);
asserts.isapprox(ax.YLim, [-1.0329 1.03377], 1e-4);
close(f);
%=============================================================================
% the same when the data ends at zero
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
plot(-x, cos(x));
daspect([1 1 1]);
pbaspect([3 1 1]);
drawnow();
ax = gca();
asserts.isequal(ax.XLim(2), 0);
asserts.isequal(ax.XTick(end), 0);
close(f);
%=============================================================================
