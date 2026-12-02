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
% A plot closes the frame (Box on) only when NextPlot is 'replace'.
%=============================================================================
withBox = {@(ax) plot(ax, 1:10), @(ax) area(ax, 1:3), @(ax) stem(ax, 1:3), @(ax) stairs(ax, 1:3), ...
  @(ax) bar(ax, 1:3), @(ax) barh(ax, 1:3), @(ax) quiver(ax, 1:3, 1:3, [1 1 1], [1 1 1]), ...
  @(ax) errorbar(ax, 1:3, 1:3, [0.1 0.1 0.1]), @(ax) fill(ax, [0 1 1], [0 0 1], 'r'), ...
  @(ax) histogram(ax, 1:20), @(ax) contour(ax, peaks(10)), @(ax) semilogy(ax, 1:3), @(ax) loglog(ax, 1:3)};
for k = 1:numel(withBox)
  fn = withBox{k};
  f = figure('Visible', 'off');
  ax = axes('Parent', f, 'Box', 'off');
  fn(ax);
  assert_isequal(char(ax.Box), 'on');
  close(f);
  for mode = {'replacechildren', 'add'}
    f = figure('Visible', 'off');
    ax = axes('Parent', f, 'Box', 'off', 'NextPlot', mode{1});
    fn(ax);
    assert_isequal(char(ax.Box), 'off');
    close(f);
  end
end
%=============================================================================
% scatter leaves the frame open
f = figure('Visible', 'off');
ax = axes('Parent', f);
scatter(ax, 1:3, 1:3);
assert_isequal(char(ax.Box), 'off');
close(f);
%=============================================================================
% the current axes follows the same rule
f = figure('Visible', 'off');
ax = axes('Parent', f, 'NextPlot', 'replacechildren');
plot(1:3);
assert_isequal(char(ax.Box), 'off');
bar(1:3);
assert_isequal(char(ax.Box), 'off');
close(f);
%=============================================================================
% a plot into a group closes the frame but does not reset the axes
f = figure('Visible', 'off');
ax = axes('Parent', f, 'Box', 'off', 'Tag', 'g');
g = hggroup('Parent', ax);
plot(g, 1:3);
assert_isequal(char(ax.Box), 'on');
assert_isequal(ax.Tag, 'g');
close(f);
%=============================================================================
