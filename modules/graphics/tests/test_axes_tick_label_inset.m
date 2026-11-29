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
% The tight inset counts the tick labels as they are drawn: a turned x tick label hangs
% from its tick by its end, and a power of ten is not as wide as its markup.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes('Parent', f, 'Units', 'pixels');
plot(ax, 1:3, 1:3);
set(ax, 'XTick', 1:3, 'XTickLabel', {'first label', 'second label', 'third label'});
drawnow();
flat = ax.TightInset;
% flat labels pass both ends of the ruler by half their width
assert_istrue(flat(1) > 20 && flat(3) > 20);
assert_istrue(abs(flat(1) - flat(3)) < 6);
% turned up to the right, the text hangs to the left of its tick
xtickangle(ax, 45);
drawnow();
rising = ax.TightInset;
assert_istrue(rising(1) > flat(1) + 8);
assert_istrue(rising(3) < flat(3) - 8);
assert_istrue(rising(2) > flat(2) + 30);
% turned down to the right, it hangs to the right
xtickangle(ax, -45);
drawnow();
falling = ax.TightInset;
assert_istrue(falling(3) > flat(3) + 8);
assert_isapprox(falling(2), rising(2), 1e-9);
% upright, it is centred under its tick
xtickangle(ax, 90);
drawnow();
upright = ax.TightInset;
assert_istrue(upright(3) < 10);
assert_istrue(upright(2) > rising(2));
close(f);
%=============================================================================
% a y tick label turned by 45 degrees hangs under its tick
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes('Parent', f, 'Units', 'pixels');
plot(ax, 1:10, 1:10);
drawnow();
flat = ax.TightInset;
ytickangle(ax, 45);
drawnow();
turned = ax.TightInset;
assert_istrue(turned(4) < flat(4));
assert_istrue(abs(turned(1) - flat(1)) < 4);
close(f);
%=============================================================================
% powers of ten of a log ruler
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes('Parent', f, 'Units', 'pixels');
semilogy(ax, 1:10, 10 .^ (1:10));
drawnow();
logInset = ax.TightInset;
labels = ax.YTickLabel;
assert_isequal(labels{end}, '10^{10}');
% about the width of "1010" and its gap, far from the width of the markup
assert_istrue(logInset(1) > 24 && logInset(1) < 38);
% the raised power makes the label taller: more room above the box
assert_istrue(logInset(4) > 8.5 && logInset(4) < 12);
close(f);
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes('Parent', f, 'Units', 'pixels');
semilogx(ax, 10 .^ (1:10), 1:10);
drawnow();
logInset = ax.TightInset;
assert_istrue(logInset(2) > 22.5 && logInset(2) < 27);
assert_istrue(logInset(3) > 9 && logInset(3) < 17);
close(f);
%=============================================================================
