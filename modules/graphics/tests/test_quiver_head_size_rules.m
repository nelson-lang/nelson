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
% Arrowheads: 0.33 * MaxHeadSize times the largest extent of the arrows, at most
% five times their own arrow, barbs opening to a quarter of the head length; the
% barbs count in the limits, which follow the ticks; a marker in the line spec
% turns the heads off.
%=============================================================================
function test_quiver_head_size_rules()
  % automatic limits follow the ticks
  ax = newAxes([400 300]);
  quiver(ax, 1:3, 1:3, 1:3, 1:3);
  drawnow();
  assert_isapprox(ax.XLim, [1 4.0392], 1e-4);
  assert_isequal(ax.YLim, [1 4.5]);
  delete(ax.Parent);
  % horizontal arrows: the barbs reach below and above the bases
  ax = newAxes([400 300]);
  quiver(ax, 1:3, 1:3, [1 1 1], [0 0 0]);
  drawnow();
  assert_isequal(ax.XLim, [1 5]);
  assert_isequal(ax.YLim, [0.5 3.5]);
  ax.XLimitMethod = 'tight';
  ax.YLimitMethod = 'tight';
  drawnow();
  assert_isapprox(ax.XLim, [1 4.4697], 1e-4);
  assert_isapprox(ax.YLim, [0.94275 3.0572], 1e-4);
  delete(ax.Parent);
  % without heads, the limits are the arrows
  ax = newAxes([400 300]);
  quiver(ax, 1:3, 1:3, [1 1 1], [0 0 0], 'ShowArrowHead', 'off');
  ax.YLimitMethod = 'tight';
  drawnow();
  assert_isequal(ax.YLim, [1 3]);
  delete(ax.Parent);
  % the head of a short arrow is capped by its own length
  ax = newAxes([560 420]);
  quiver(ax, [0 0], [0 1], [0.1 10], [0 0], 0);
  ax.YLimitMethod = 'tight';
  drawnow();
  assert_isapprox(ax.YLim, [-0.00825 1.165], 1e-10);
  delete(ax.Parent);
  % MaxHeadSize scales the heads
  ax = newAxes([400 300]);
  quiver(ax, [0 0], [0 1], [1 1], [0 0], 0, 'MaxHeadSize', 0.5);
  ax.YLimitMethod = 'tight';
  drawnow();
  assert_isapprox(ax.YLim, [-0.04125 1.04125], 1e-10);
  delete(ax.Parent);
  % quiver3: barbs across the arrow, in the x-y plane
  f = figure('Visible', 'off');
  h = quiver3([0 1 2], [0 1 0], [0 0 1], [1 0 -1], [0 1 0], [0.5 0.5 1], 0);
  ax = ancestor(h, 'axes');
  drawnow();
  assert_isequal(ax.YLim, [-0.5 2]);
  ax.YLimitMethod = 'tight';
  drawnow();
  assert_isapprox(ax.YLim, [-0.033 2], 1e-10);
  delete(f);
  % a marker in the line spec turns the heads off
  f = figure('Visible', 'off');
  h = quiver(1:3, 1:3, 1:3, 1:3, 'o');
  assert_isequal(char(h.ShowArrowHead), 'off');
  h = quiver(1:3, 1:3, 1:3, 1:3, 'r--');
  assert_isequal(char(h.ShowArrowHead), 'on');
  h = quiver(1:3, 1:3, 1:3, 1:3, 'o', 'ShowArrowHead', 'on');
  assert_isequal(char(h.ShowArrowHead), 'on');
  h = quiver3([0 1 2], [0 1 0], [0 0 1], [1 0 -1], [0 1 0], [0.5 0.5 1], 0, 'r--o');
  assert_isequal(char(h.ShowArrowHead), 'off');
  delete(f);
end
%=============================================================================
function ax = newAxes(sz)
  f = figure('Visible', 'off', 'Position', [100 100 sz]);
  ax = axes(f);
end
%=============================================================================
