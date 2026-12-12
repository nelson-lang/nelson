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
% A container with Scrollable 'on' shows its children through a viewport placed at
% ScrollableViewportLocation (lower-left corner, from 1); scroll moves it.
%=============================================================================
function test_ui_scrollable()
  uf = uifigure('Position', [100 100 400 300], 'Visible', 'off');
  p = uipanel(uf, 'Position', [20 20 200 150], 'Scrollable', 'on');
  high = uibutton(p, 'Position', [10 300 100 22]);
  low = uibutton(p, 'Position', [10 10 100 22]);
  assert_isequal(p.ScrollableViewportLocation, [1 1]);
  % a hidden property
  assert_isfalse(any(strcmp(properties(p), 'ScrollableViewportLocation')));
  assert_isfalse(any(strcmp(properties(uf), 'ScrollableViewportLocation')));
  % viewport 198 x 148 (the border deducted), content up to the top of the high button:
  % the lower-left corner of the viewport goes from [1 1] to [1 174]
  assert_isequal(nelson.graphics.internal.scrollableExtent(p), [1 1 1 174]);
  % until it is set, the viewport shows the top of the content and the location follows
  [shown, bars] = describe(uf, [high, low, p]);
  assert_isequal(shown, [true, false, true]);
  assert_isequal(p.ScrollableViewportLocation, [1 174]);
  assert_isequal(bars.data.scroll.y, 174);
  assert_isequal(bars.data.scroll.maxY, 174);
  % a vertical bar only: it takes 17 pixels of the width
  assert_istrue(bars.data.scroll.vertical);
  assert_isfalse(bars.data.scroll.horizontal);
  assert_isequal(bars.data.scroll.viewWidth, 181);
  %---------------------------------------------------------------------------
  scroll(p, 'bottom');
  assert_isequal(p.ScrollableViewportLocation, [1 1]);
  shown = describe(uf, [high, low]);
  assert_isequal(shown, [false, true]);
  scroll(p, 'top');
  assert_isequal(p.ScrollableViewportLocation, [1 174]);
  % a location out of the content is kept in it
  scroll(p, 50, 1000);
  assert_isequal(p.ScrollableViewportLocation, [1 174]);
  scroll(p, 'bottomright');
  assert_isequal(p.ScrollableViewportLocation, [1 1]);
  %---------------------------------------------------------------------------
  % a button half out of the viewport is cut at its top, not hidden
  scroll(p, 1, 160);
  [~, ~, item] = describe(uf, high);
  assert_isequal(numel(item.clipInset), 4);
  assert_istrue(item.clipInset(1) > 0);
  assert_isequal(item.clipInset(2:4), [0; 0; 0]);
  %---------------------------------------------------------------------------
  % the page scrolls the container through the action channel
  nelson.graphics.internal.webUicontrolAction(p, 0, '{"scroll":[1,174]}');
  assert_isequal(p.ScrollableViewportLocation, [1 174]);
  shown = describe(uf, [high, low]);
  assert_isequal(shown, [true, false]);
  %---------------------------------------------------------------------------
  % content that fits: no scroll bars
  delete(high);
  [~, bars] = describe(uf, low);
  assert_istrue(isempty(bars));
  %---------------------------------------------------------------------------
  % Scrollable 'off': children are not shifted, scroll only warns
  p.Scrollable = 'off';
  lastwarn('');
  scroll(p, 'top');
  [~, id] = lastwarn();
  assert_isequal(id, 'Nelson:scroll:notScrollable');
  assert_isequal(nelson.graphics.internal.scrollableExtent(p), []);
  assert_checkerror('scroll(low, ''top'')', ...
    _('First argument must be a figure, panel, tab, button group or grid layout.'));
  p.Scrollable = 'on';
  assert_checkerror('scroll(p, ''middle'')', ...
    _(['Location must be ''top'', ''bottom'', ''left'', ', ...
    '''right'', ''topleft'', ''topright'', ''bottomleft'' or ''bottomright''.']));
  %---------------------------------------------------------------------------
  % a set location stays where it is when the content grows
  p.ScrollableViewportLocation = [1 20];
  uibutton(p, 'Position', [10 400 100 22]);
  describe(uf, low);
  assert_isequal(p.ScrollableViewportLocation, [1 20]);
  %---------------------------------------------------------------------------
  % a grid layout overflows downward: its viewport goes below 1
  f2 = uifigure('Position', [100 100 400 300], 'Visible', 'off');
  g = uigridlayout(f2, [5 1], 'RowHeight', {100, 100, 100, 100, 100}, 'Scrollable', 'on');
  rows = gobjects(1, 5);
  for k = 1:5
    rows(k) = uibutton(g, 'Text', sprintf('B%d', k));
  end
  shown = describe(f2, rows);
  assert_isequal(shown, [true, true, true, false, false]);
  % its columns leave room for the vertical bar
  assert_isequal(rows(1).Position(3), 363);
  assert_isequal(g.ScrollableViewportLocation, [1 1]);
  scroll(g, 'bottom');
  assert_isequal(g.ScrollableViewportLocation, [1 -259]);
  shown = describe(f2, rows);
  assert_isequal(shown, [false, false, true, true, true]);
  scroll(g, 'top');
  assert_isequal(g.ScrollableViewportLocation, [1 1]);
  delete(f2);
  %---------------------------------------------------------------------------
  % a tab scrolls the same way
  tg = uitabgroup(uf, 'Position', [230 20 160 200]);
  t = uitab(tg, 'Scrollable', 'on');
  far = uibutton(t, 'Position', [300 10 60 22]);
  shown = describe(uf, far);
  assert_isequal(shown, false);
  scroll(t, 'right');
  shown = describe(uf, far);
  assert_isequal(shown, true);
  delete(uf);
  %---------------------------------------------------------------------------
  % a uifigure scrolls its own ui children
  uf = uifigure('Position', [100 100 400 300], 'Visible', 'off', 'Scrollable', 'on');
  high = uibutton(uf, 'Position', [10 500 100 22]);
  low = uibutton(uf, 'Position', [10 10 100 22]);
  [shown, bars] = describe(uf, [high, low]);
  assert_isequal(shown, [true, false]);
  assert_isequal(uf.ScrollableViewportLocation, [1 222]);
  assert_isequal(bars.handle, nelson.graphics.internal.webGraphicsHandle(uf, 'number'));
  scroll(uf, 'bottom');
  assert_isequal(uf.ScrollableViewportLocation, [1 1]);
  shown = describe(uf, [high, low]);
  assert_isequal(shown, [false, true]);
  delete(uf);
end
%=============================================================================
function [shown, bars, item] = describe(fig, objects)
  % which of `objects` the web display list shows, the scroll bars entry and the
  % entry of the last object
  s = jsondecode(nelson.graphics.internal.webDisplayList(fig));
  controls = s.controls;
  if ~iscell(controls)
    controls = num2cell(controls);
  end
  shown = false(1, numel(objects));
  bars = [];
  item = [];
  for k = 1:numel(controls)
    c = controls{k};
    if strcmp(c.style, 'scrollbars')
      bars = c;
      continue
    end
    for j = 1:numel(objects)
      if c.handle == nelson.graphics.internal.webGraphicsHandle(objects(j), 'number')
        shown(j) = true;
        item = c;
      end
    end
  end
end
%=============================================================================
