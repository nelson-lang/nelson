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
% The plot box of an auto-placed axes leaves, on each side of its outer box, the larger of
% the default margin (13 %, 11 %, 9.5 % and 7.5 %) and the room its tick labels, labels
% and title take (TightInset). That room is counted between whole pixels and moved to the
% edges of the default box: 72.8, 46.2, 53.2 and 31.5 pixels are 73, 46, 53 and 31 whole ones.
%=============================================================================
figureSize = [560 420];
defaultMargins = [0.13 0.11 0.095 0.075] .* [figureSize figureSize];
wholeShift = [-0.2 0.2 0.2 0.5];
%=============================================================================
% default decorations fit in the default margins
[f, ax] = pixelAxes(figureSize);
plot(ax, 1:3);
title(ax, 'T');
xlabel(ax, 'x');
ylabel(ax, 'y');
drawnow();
assert_isapprox(margins(ax), defaultMargins, 1e-6);
close(f);
%=============================================================================
% a large label takes its room on its own side only, and gives it back
sides = {'xlabel', 2; 'ylabel', 1; 'title', 4};
for k = 1:size(sides, 1)
  [f, ax] = pixelAxes(figureSize);
  plot(ax, 1:3);
  side = sides{k, 2};
  switch sides{k, 1}
    case 'xlabel'
      h = xlabel(ax, 'HHH', 'FontSize', 40);
    case 'ylabel'
      h = ylabel(ax, 'HHH', 'FontSize', 40);
    case 'title'
      h = title(ax, 'HHH', 'FontSize', 40);
  end
  got = margins(ax);
  inset = insets(ax);
  assert_istrue(inset(side) > defaultMargins(side) + 10);
  assert_isapprox(got(side), inset(side) + wholeShift(side), 1e-6);
  others = setdiff(1:4, side);
  assert_isapprox(got(others), defaultMargins(others), 1e-6);
  assert_isequal(ax.PositionConstraint, 'outerposition');
  h.FontSize = 11;
  assert_isapprox(margins(ax), defaultMargins, 1e-6);
  close(f);
end
%=============================================================================
% the tick labels count too: a large font, and an axis on the right
[f, ax] = pixelAxes(figureSize);
plot(ax, 1:3);
ax.FontSize = 30;
drawnow();
got = margins(ax);
inset = insets(ax);
assert_istrue(inset(2) > defaultMargins(2));
assert_isapprox(got, max(defaultMargins, inset + wholeShift), 1e-6);
close(f);
[f, ax] = pixelAxes(figureSize);
plot(ax, 1:3);
ax.YAxisLocation = 'right';
ylabel(ax, 'HHH', 'FontSize', 40);
got = margins(ax);
assert_isapprox(got(3), insets(ax)(3) + wholeShift(3), 1e-6);
assert_isapprox(got([1 2 4]), defaultMargins([1 2 4]), 1e-6);
close(f);
%=============================================================================
% two lines of title, a title over a subtitle
[f, ax] = pixelAxes(figureSize);
plot(ax, 1:3);
title(ax, {'HHH', 'HHH'}, 'FontSize', 20);
oneBlock = margins(ax);
assert_isapprox(oneBlock(4), insets(ax)(4) + wholeShift(4), 1e-6);
assert_istrue(oneBlock(4) > 55);
close(f);
[f, ax] = pixelAxes(figureSize);
plot(ax, 1:3);
title(ax, 'HHH');
subtitle(ax, 'HHH');
drawnow();
got = margins(ax);
assert_isapprox(got(4), max(defaultMargins(4), insets(ax)(4) + wholeShift(4)), 1e-6);
assert_istrue(got(4) > defaultMargins(4));
close(f);
%=============================================================================
% a title takes its line height as rounded ascent plus rounded descent (20 pixels at 13 bold
% points) and a quarter point per point above the box
titleCases = [13 24.3333333 342.3; 22 40.3333333 332.9666667; 26 46.6666667 326.6333333];
for k = 1:size(titleCases, 1)
  [f, ax] = pixelAxes(figureSize);
  plot(ax, 1:10);
  title(ax, 'T', 'FontSize', titleCases(k, 1));
  drawnow();
  inset = insets(ax);
  assert_isapprox(inset(4), titleCases(k, 2), 0, 1e-6);
  set(ax, 'Units', 'pixels');
  assert_isapprox(ax.Position(4), titleCases(k, 3), 0, 1e-6);
  close(f);
end
%=============================================================================
% a 3D view follows the same rule
[f, ax] = pixelAxes(figureSize);
surf(ax, peaks(10));
zlabel(ax, 'HHH', 'FontSize', 40);
drawnow();
got = margins(ax);
inset = insets(ax);
assert_istrue(inset(1) > defaultMargins(1));
assert_isapprox(got, max(defaultMargins, inset + wholeShift), 1e-6);
% its decorations are measured where the box starts, at the default margins
assert_isapprox(inset(1), 89.69447, 0, 1e-4);
set(ax, 'Units', 'pixels');
assert_isapprox(ax.Position(1), 90.49447, 0, 1e-4);
close(f);
%=============================================================================
% a Position given by the user is kept
f = figure('Visible', 'off', 'Position', [100 100 figureSize]);
ax = axes('Parent', f, 'Units', 'pixels', 'Position', [80 60 400 300]);
plot(ax, 1:3);
xlabel(ax, 'HHH', 'FontSize', 40);
title(ax, 'HHH', 'FontSize', 40);
drawnow();
assert_isequal(ax.Position, [80 60 400 300]);
close(f);
%=============================================================================
% an axes placed by default in a figure of the given size
function [f, ax] = pixelAxes(figureSize)
  f = figure('Visible', 'off', 'Position', [100 100 figureSize]);
  ax = axes('Parent', f);
end
%=============================================================================
% TightInset in pixels
function inset = insets(ax)
  units = ax.Units;
  set(ax, 'Units', 'pixels');
  inset = ax.TightInset;
  set(ax, 'Units', units);
end
%=============================================================================
% [left bottom right top] between the outer box and the plot box, in pixels
function m = margins(ax)
  units = ax.Units;
  set(ax, 'Units', 'pixels');
  p = ax.Position;
  o = ax.OuterPosition;
  set(ax, 'Units', units);
  m = [p(1) - o(1), p(2) - o(2), o(1) + o(3) - p(1) - p(3), o(2) + o(4) - p(2) - p(4)];
end
%=============================================================================
