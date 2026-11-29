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
% The default margins of the plot box are shares of the outer box in normalized units; in
% other units they are lengths, the ones the axes had when its units changed.
%=============================================================================
f = figure('Visible', 'off', 'Position', [50 50 560 420]);
ax = axes('Parent', f, 'OuterPosition', [0.2 0.3 0.6 0.5]);
plot(ax, [0 1], [0 1]);
drawnow();
assert_isapprox(ax.Position, [0.2 + 0.13 * 0.6, 0.3 + 0.11 * 0.5, 0.775 * 0.6, 0.815 * 0.5], 1e-9);
% changing the units does not move the plot box
before = ax.Position .* [560 420 560 420];
set(ax, 'Units', 'pixels');
drawnow();
after = ax.Position;
assert_istrue(all(abs(after(3:4) - before(3:4)) < 0.01));
assert_istrue(all(abs(after(1:2) - before(1:2)) < 1.01));
close(f);
%=============================================================================
f = figure('Visible', 'off', 'Position', [50 50 560 420]);
ax = axes('Parent', f, 'Units', 'pixels', 'OuterPosition', [50 60 300 200]);
plot(ax, [0 1], [0 1]);
drawnow();
% margins of a 560 x 420 parent: 72.8 and 53.2 sideways, 46.2 and 31.5 upwards
assert_istrue(all(abs(ax.Position - [122.8 106.2 174 122.3]) < 0.05));
close(f);
