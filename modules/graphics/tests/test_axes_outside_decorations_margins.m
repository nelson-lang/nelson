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
% An outside legend or colorbar takes room in the outer box of its axes. In normalized
% units the plot box keeps margins that are shares of the outer box that is left (13 % and
% 9.5 % of its width, 11 % and 7.5 % of its height); when the units change, the margins
% become lengths, counted on the outer box as it was before the decoration.
%=============================================================================
figureSize = [560 420];
ratios = [0.13 0.11 0.775 0.815];
f = figure('Visible', 'off', 'Position', [50 50 figureSize]);
ax = axes('Parent', f);
plot(ax, 1:10);
colorbar(ax);
drawnow();
outer = ax.OuterPosition;
assert_istrue(outer(3) < 0.95);
expected = [outer(1) + ratios(1) * outer(3), outer(2) + ratios(2) * outer(4), ...
  ratios(3) * outer(3), ratios(4) * outer(4)];
assert_isapprox(ax.Position, expected, 1e-6);
% in pixels the left and right margins are those of the whole figure
set(ax, 'Units', 'pixels');
drawnow();
box = ax.Position;
outerPixels = ax.OuterPosition;
assert_istrue(abs(box(1) - outerPixels(1) - 0.13 * figureSize(1)) < 0.1);
assert_istrue(abs(outerPixels(1) + outerPixels(3) - box(1) - box(3) - 0.095 * figureSize(1)) < 0.1);
assert_istrue(all(abs(box([2 4]) - [47.2 342.3]) < 0.1));
close(f);
%=============================================================================
% legend on the right
f = figure('Visible', 'off', 'Position', [50 50 figureSize]);
ax = axes('Parent', f);
plot(ax, [0 1], [0 1]);
legend(ax, 'data', 'Location', 'eastoutside');
drawnow();
outer = ax.OuterPosition;
assert_istrue(abs(outer(3) * figureSize(1) - 470.3) < 2);
assert_isapprox(ax.Position, [ratios(1) * outer(3), 0.11, ratios(3) * outer(3), 0.815], 1e-6);
close(f);
%=============================================================================
% A label added after the colorbar takes more room under the plot box: the colorbar and
% the outer box follow, the label does not run into the colorbar.
f = figure('Visible', 'off', 'Position', [50 50 figureSize]);
ax = axes('Parent', f);
imagesc(ax, magic(8));
cb = colorbar(ax, 'southoutside');
xlabel(ax, {'a', 'b'});
drawnow();
drawnow();
box = ax.Position .* [figureSize figureSize];
assert_istrue(abs(box(2) - 166) < 2);
assert_istrue(abs(box(4) - 230.8) < 2);
inset = ax.TightInset .* [figureSize figureSize];
colorbarBox = cb.Position .* [figureSize figureSize];
assert_istrue(colorbarBox(2) + colorbarBox(4) <= box(2) - inset(2) + 0.5);
close(f);
