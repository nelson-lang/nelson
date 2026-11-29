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
% A ruler label turned by the user is anchored by the side of its box that faces the
% ruler, is drawn with its Rotation, and the plot box makes room for it.
%=============================================================================
% side that faces the ruler, by quarter of the Rotation
cases = { ...
  'y', 'left', 0, 'right', 'middle'; ...
  'y', 'left', 30, 'right', 'middle'; ...
  'y', 'left', 45, 'center', 'bottom'; ...
  'y', 'left', 90, 'center', 'bottom'; ...
  'y', 'left', 135, 'left', 'middle'; ...
  'y', 'left', 180, 'left', 'middle'; ...
  'y', 'left', 225, 'center', 'top'; ...
  'y', 'left', 270, 'center', 'top'; ...
  'y', 'left', 315, 'right', 'middle'; ...
  'y', 'left', -45, 'right', 'middle'; ...
  'y', 'right', 0, 'left', 'middle'; ...
  'y', 'right', 45, 'center', 'top'; ...
  'y', 'right', 135, 'right', 'middle'; ...
  'y', 'right', 225, 'center', 'bottom'; ...
  'y', 'right', 315, 'left', 'middle'; ...
  'x', 'bottom', 0, 'center', 'top'; ...
  'x', 'bottom', 30, 'center', 'top'; ...
  'x', 'bottom', 45, 'right', 'middle'; ...
  'x', 'bottom', 90, 'right', 'middle'; ...
  'x', 'bottom', 135, 'center', 'bottom'; ...
  'x', 'bottom', 225, 'left', 'middle'; ...
  'x', 'bottom', 315, 'center', 'top'; ...
  'x', 'top', 0, 'center', 'bottom'; ...
  'x', 'top', 45, 'left', 'middle'; ...
  'x', 'top', 135, 'center', 'top'; ...
  'x', 'top', 225, 'right', 'middle'; ...
  'x', 'top', 315, 'center', 'bottom'};
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
for k = 1:size(cases, 1)
  clf(f);
  ax = axes('Parent', f);
  if cases{k, 1} == 'y'
    ax.YAxisLocation = cases{k, 2};
    h = ylabel(ax, 'HHHH');
  else
    ax.XAxisLocation = cases{k, 2};
    h = xlabel(ax, 'HHHH');
  end
  h.Rotation = cases{k, 3};
  assert_isequal(h.Rotation, cases{k, 3});
  assert_isequal(h.HorizontalAlignment, cases{k, 4});
  assert_isequal(h.VerticalAlignment, cases{k, 5});
end
close(f);
%=============================================================================
% an alignment given by the user is kept
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes('Parent', f);
h = ylabel(ax, 'HHHH', 'HorizontalAlignment', 'left');
h.Rotation = 0;
assert_isequal(h.HorizontalAlignment, 'left');
assert_isequal(h.VerticalAlignment, 'middle');
close(f);
%=============================================================================
% the label is drawn flat, left of the tick labels, and the plot box makes room for it
figureSize = [560 420];
f = figure('Visible', 'off', 'Position', [100 100 figureSize], 'Color', [1 1 1]);
ax = axes('Parent', f, 'XColor', [0.85 0.85 0.85], 'YColor', [0.85 0.85 0.85], 'Box', 'off');
h = ylabel(ax, 'HHHH', 'FontSize', 20, 'Color', [0 0 0]);
drawnow();
ax.Units = 'pixels';
upright = ax.Position;
uprightInset = ax.TightInset;
h.Rotation = 0;
drawnow();
flat = ax.Position;
flatInset = ax.TightInset;
assert_istrue(flatInset(1) > uprightInset(1) + 30);
% the room counts between whole pixels: 72.8 pixels on the left are 73 whole ones
assert_isapprox(flat(1) - 1, flatInset(1) - 0.2, 1e-6);
assert_istrue(flat(1) > upright(1) + 20);
assert_isapprox(flat(1) + flat(3), upright(1) + upright(3), 1e-6);
frame = getframe(f);
cdata = frame.cdata;
scale = size(cdata, 2) / figureSize(1);
[rows, cols] = find(all(cdata < 110, 3));
inkWidth = (max(cols) - min(cols) + 1) / scale;
inkHeight = (max(rows) - min(rows) + 1) / scale;
assert_istrue(inkWidth > 2 * inkHeight);
% its right end a few pixels left of the tick labels
gap = (flat(1) - 1) - max(cols) / scale;
assert_istrue(gap > 24 && gap < 38);
close(f);
%=============================================================================
