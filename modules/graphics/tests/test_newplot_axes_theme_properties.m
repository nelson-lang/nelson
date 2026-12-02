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
% Which axes properties set at creation survive a plotting function, for each NextPlot value.
%=============================================================================
bg = [0.08 0.09 0.11];
gr = [0.6 0.6 0.6];
theme = {'Color', bg, 'XColor', gr, 'YColor', gr, 'GridAlpha', 0.12, 'TickDir', 'out', 'XGrid', 'on', ...
  'LineWidth', 2, 'Tag', 'th'};
highLevel = {@(ax) plot(ax, 1:10), @(ax) scatter(ax, 1:3, 1:3), @(ax) bar(ax, 1:3), @(ax) area(ax, 1:3), ...
  @(ax) surf(ax, peaks(5)), @(ax) imagesc(ax, magic(3)), @(ax) image(ax, magic(3)), ...
  @(ax) contour(ax, peaks(10)), @(ax) histogram(ax, 1:20), @(ax) stairs(ax, 1:3), @(ax) stem(ax, 1:3), ...
  @(ax) mesh(ax, peaks(5))};
lowLevel = {@(ax) line(ax, 1:3, 1:3), @(ax) patch(ax, [0 1 1], [0 0 1], 'r'), ...
  @(ax) surface(ax, peaks(5)), @(ax) text(ax, 0.5, 0.5, 'a')};
%=============================================================================
% 'replace': a high-level function resets the axes, a low-level one keeps it
for k = 1:numel(highLevel)
  f = figure('Visible', 'off');
  ax = axes('Parent', f, theme{:}, 'Position', [0.2 0.2 0.6 0.6]);
  fn = highLevel{k};
  fn(ax);
  assert_isequal(ax.Color, [1 1 1]);
  assert_isapprox(ax.XColor, [0.129411764705882 0.129411764705882 0.129411764705882], 1e-9);
  assert_isequal(ax.GridAlpha, 0.15);
  % surf and mesh give a 3-D view, which turns its grid on
  expectedGrid = 'off';
  if any(k == [5 12])
    expectedGrid = 'on';
  end
  assert_isequal(char(ax.XGrid), expectedGrid);
  assert_isequal(ax.LineWidth, 0.5);
  assert_isequal(ax.Tag, '');
  assert_isapprox(ax.Position, [0.2 0.2 0.6 0.6], 1e-9);
  close(f);
end
for k = 1:numel(lowLevel)
  f = figure('Visible', 'off');
  ax = axes('Parent', f, theme{:});
  fn = lowLevel{k};
  fn(ax);
  assert_isequal(ax.Color, bg);
  assert_isequal(ax.XColor, gr);
  assert_isequal(ax.TickDir, 'out');
  assert_isequal(ax.Tag, 'th');
  close(f);
end
%=============================================================================
% 'replacechildren' and 'add' keep every property
modes = {'replacechildren', 'add'};
for m = 1:numel(modes)
  for k = 1:numel(highLevel)
    f = figure('Visible', 'off');
    ax = axes('Parent', f, theme{:}, 'NextPlot', modes{m});
    fn = highLevel{k};
    fn(ax);
    assert_isequal(ax.Color, bg);
    assert_isequal(ax.XColor, gr);
    assert_isequal(ax.YColor, gr);
    assert_isequal(ax.GridAlpha, 0.12);
    assert_isequal(ax.TickDir, 'out');
    assert_isequal(char(ax.XGrid), 'on');
    assert_isequal(ax.LineWidth, 2);
    assert_isequal(ax.Tag, 'th');
    assert_isequal(ax.NextPlot, modes{m});
    close(f);
  end
end
%=============================================================================
% hold off after hold on: the next plot resets again
f = figure('Visible', 'off');
ax = axes('Parent', f, theme{:});
hold(ax, 'on');
plot(ax, 1:3);
assert_isequal(ax.Color, bg);
hold(ax, 'off');
plot(ax, 1:3);
assert_isequal(ax.Color, [1 1 1]);
assert_isequal(ax.Tag, '');
close(f);
%=============================================================================
% properties set after the plot survive a low-level addition, not the next plot
f = figure('Visible', 'off');
ax = axes('Parent', f);
plot(ax, 1:3);
set(ax, 'Color', bg, 'TickDir', 'out');
line(ax, 1:3, 3:-1:1);
assert_isequal(ax.Color, bg);
assert_isequal(ax.TickDir, 'out');
plot(ax, 1:3);
assert_isequal(ax.Color, [1 1 1]);
assert_isequal(ax.TickDir, 'in');
close(f);
%=============================================================================
% the figure itself is not reset
f = figure('Visible', 'off', 'Color', bg);
plot(1:3);
assert_isequal(f.Color, bg);
close(f);
%=============================================================================
