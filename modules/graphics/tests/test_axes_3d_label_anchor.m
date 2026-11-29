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
% A flat x or y label of a 3D view hangs from its top at the point of its ruler a quarter of
% its length from its lower end, moved sideways by the tick and the tick labels, and down by
% the tick. A level ruler takes its lower limit for that end. A view along a data axis puts
% its ruler as a slightly larger azimuth or elevation would.
%=============================================================================
function anchor = label_anchor(h)
  set(h, 'Units', 'pixels');
  e = h.Extent;
  if strcmp(h.HorizontalAlignment, 'left')
    anchor = [e(1), e(2) + e(4)];
  else
    anchor = [e(1) + e(3), e(2) + e(4)];
  end
  set(h, 'Units', 'data');
end
%=============================================================================
% {view, x label alignment and anchor, y label alignment and anchor} in pixels of the axes
cases = { ...
  [-37.5 30], 'left', [288.2 -4.7], 'right', [105.0 0.3]; ...
  [120 30], 'left', [353.9 2.0], 'right', [169.3 -8.2]; ...
  [30 10], 'right', [169.4 -15.8], 'left', [353.8 -11.4]; ...
  [-37.5 60], 'left', [288.5 4.7], 'right', [104.6 12.7]};
for k = 1:size(cases, 1)
  f = figure('Visible', 'off', 'Position', [50 50 560 420]);
  ax = axes('Parent', f);
  surf(ax, peaks(10));
  view(ax, cases{k, 1});
  hx = xlabel(ax, 'XXXX');
  hy = ylabel(ax, 'YYYY');
  drawnow();
  asserts.isequal(hx.HorizontalAlignment, cases{k, 2});
  asserts.isequal(hy.HorizontalAlignment, cases{k, 4});
  asserts.isequal(hx.VerticalAlignment, 'top');
  asserts.isapprox(label_anchor(hx), cases{k, 3}, 0, 3);
  asserts.isapprox(label_anchor(hy), cases{k, 5}, 0, 3);
  close(f);
end
%=============================================================================
% a level ruler hangs its label from the quarter next to its lower limit
f = figure('Visible', 'off', 'Position', [50 50 560 420]);
ax = axes('Parent', f);
surf(ax, peaks(10));
view(ax, 0, 30);
hx = xlabel(ax, 'XXXX');
hy = ylabel(ax, 'YYYY');
hz = zlabel(ax, 'ZZZZ');
drawnow();
asserts.isequal(hx.HorizontalAlignment, 'right');
asserts.isapprox(label_anchor(hx), [67.7 -25.9], 0, 3);
% seen along y, the y ruler is on the right and the z ruler at the front
asserts.istrue(hy.Position(1) > 10);
asserts.isapprox(hz.Position(2), 0, 0, 0.5);
view(ax, 90, 30);
drawnow();
asserts.istrue(hx.Position(2) > 10);
asserts.isapprox(hz.Position(1), 10, 0, 0.5);
asserts.isapprox(label_anchor(hy), [67.7 -25.9], 0, 3);
% a level view puts its rulers at the front, as seen from slightly above
view(ax, 45, 0);
drawnow();
asserts.istrue(hx.Position(2) < 0);
asserts.isequal(hx.HorizontalAlignment, 'right');
asserts.isequal(hy.HorizontalAlignment, 'left');
close(f);
