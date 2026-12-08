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
% The default bubble legend sits inside the top-right corner of its axes.
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
bubblechart(ax, [1 2 3 4], [2 4 1 3], [10 40 70 100]);
bl = bubblelegend(ax);
drawnow();
assert_isequal(bl.Location, 'northeast');
assert_isequal(bl.Units, 'normalized');
p = bl.Position;
a = ax.Position;
assert_istrue(p(1) > a(1));
assert_istrue(p(1) + p(3) < a(1) + a(3));
assert_istrue(p(2) + p(4) < a(2) + a(4));
assert_isapprox(p(1) + p(3), 0.8864, 2e-3);
assert_isapprox(p(2) + p(4), 0.9008, 2e-3);
% the axes keep their box: the legend is drawn over them
assert_isapprox(a, [0.13 0.11 0.775 0.815], 1e-4);
%=============================================================================
% A placement outside the axes still moves it beside them.
bl.Location = 'eastoutside';
drawnow();
p = bl.Position;
assert_istrue(p(1) >= ax.Position(1) + ax.Position(3));
close(f);
%=============================================================================
