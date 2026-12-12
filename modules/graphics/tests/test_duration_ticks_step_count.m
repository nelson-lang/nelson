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
% A duration ruler with a one-unit format takes the finest 1, 2 or 5 times a power of
% ten step with at most ten steps across its limits, whatever the width of the axes.
widths = [300 560 900];
for w = widths
  asserts.isequal(hourTicks(w, 8), 0:8);
  asserts.isequal(hourTicks(w, 10), 0:2:10);
  asserts.isequal(hourTicks(w, 18), 0:2:18);
  asserts.isequal(hourTicks(w, 20), 0:5:20);
  % [-1.2 49.2] spans 10.08 steps of 5 hours
  asserts.isequal(hourTicks(w, 48), 0:10:40);
  asserts.isequal(hourTicks(w, 72), 0:10:70);
end
%=============================================================================
% the same for minutes and on a vertical ruler
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
plot(minutes(linspace(0, 126, 20)), rand(1, 20));
drawnow();
asserts.isequal(minutes(gca().XTick), 0:20:120);
close(f);
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
plot(rand(1, 20), hours(linspace(0, 48, 20)));
drawnow();
asserts.isequal(hours(gca().YTick), 0:10:40);
close(f);
%=============================================================================
function ticks = hourTicks(width, span)
  f = figure('Visible', 'off', 'Position', [100 100 width 420]);
  plot(hours(linspace(0, span, 20)), rand(1, 20));
  drawnow();
  ticks = hours(gca().XTick);
  close(f);
end
%=============================================================================
