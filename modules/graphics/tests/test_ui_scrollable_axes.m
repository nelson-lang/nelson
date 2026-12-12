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
% The axes of a scrollable uifigure or uipanel scroll with its ui children: their
% outer position counts in the scrolled extent, they are drawn shifted and cut by
% the bars, and the pointer reaches them where they are drawn.
%=============================================================================
uf = uifigure('Position', [100 100 400 300], 'Scrollable', 'on', 'Visible', 'off');
ax = pixel_axes(uf, [31 351 300 200]);
drawnow();
outer = ax.OuterPosition;
top = outer(2) - 1 + outer(4) - 300 + 1;
assert_isequal(nelson.graphics.internal.scrollableExtent(uf), [1 1 1 top]);
% the viewport shows the top of the content
assert_isequal(uf.ScrollableViewportLocation, [1 top]);
% the plot box is drawn shifted down by what is scrolled
box = plot_box_clip(uf);
assert_isapprox(box, [30, 300 - 550 + top - 1, 300, 200], 1);
% the pointer reaches the axes where it is drawn, read at the center of its pixel
nelson.graphics.internal.figureMouseEvent(uf, 'press', [180, 350 - (top - 1) + 100]);
assert_isapprox(ax.CurrentPoint(1, 1:2), [5 - 0.5 * 10 / 300, 50 - 0.5 * 100 / 200], 1e-9);
%---------------------------------------------------------------------------
% at the bottom the axes is out of view: its plot box is cut away
scroll(uf, 'bottom');
assert_isequal(uf.ScrollableViewportLocation, [1 1]);
box = plot_box_clip(uf);
assert_istrue(box(3) == 0 || box(4) == 0);
nelson.graphics.internal.figureMouseEvent(uf, 'press', [180 450]);
assert_isapprox(ax.CurrentPoint(1, 1:2), [5 - 0.5 * 10 / 300, 50 - 0.5 * 100 / 200], 1e-9);
delete(uf);
%=============================================================================
% a scrollable panel moves its axes too
uf = uifigure('Position', [100 100 400 300], 'Visible', 'off');
p = uipanel(uf, 'Position', [21 21 300 200], 'BorderType', 'none', 'Scrollable', 'on');
ax = pixel_axes(p, [11 151 200 150]);
drawnow();
outer = ax.OuterPosition;
range = nelson.graphics.internal.scrollableExtent(p);
top = range(4);
assert_isequal(top, outer(2) - 1 + outer(4) - 200 + 1);
assert_isequal(p.ScrollableViewportLocation, [1 top]);
nelson.graphics.internal.figureMouseEvent(uf, 'press', [130, 245 - (top - 1)]);
assert_isapprox(ax.CurrentPoint(1, 1:2), [5 - 0.5 * 10 / 200, 50 - 0.5 * 100 / 150], 1e-9);
scroll(p, 'bottom');
nelson.graphics.internal.figureMouseEvent(uf, 'press', [130 245]);
assert_isapprox(ax.CurrentPoint(1, 1:2), [5 - 0.5 * 10 / 200, 50 - 0.5 * 100 / 150], 1e-9);
delete(uf);
%=============================================================================
function ax = pixel_axes(parent, position)
  % Units before Position: the pixel Position must not be read as normalized
  ax = axes('Parent', parent);
  ax.Units = 'pixels';
  ax.Position = position;
  ax.XLim = [0 10];
  ax.YLim = [0 100];
end
%=============================================================================
function box = plot_box_clip(fig)
  % the clip of the plot box: the one as wide as the box
  s = jsondecode(nelson.graphics.internal.webDisplayList(fig));
  primitives = s.primitives;
  if ~iscell(primitives)
    primitives = num2cell(primitives);
  end
  box = [];
  for k = 1:numel(primitives)
    q = primitives{k};
    if strcmp(q.kind, 'clip') && (abs(q.w - 300) < 1 || q.w == 0 || q.h == 0)
      box = [q.x, q.y, q.w, q.h];
      return
    end
  end
end
%=============================================================================
