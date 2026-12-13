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
% Plot edit mode: plotedit states, selection by click, Shift and box, deletion,
% and the handles of a selected axes.
%=============================================================================
function test_plotedit()
  checkStates();
  checkErrors();
  checkClickSelection();
  checkBoxSelection();
  checkDelete();
  checkAxesHandles();
  checkMarkerRules();
  checkPloteditSelection();
  checkPlaceAndNudge();
  checkChartDrag();
  checkDeleteUndo();
  checkCopyPaste();
  checkSelectAll();
end
%=============================================================================
function act(f, item)
  request = struct('action', item);
  if any(strcmp(item, {'delete', 'cut', 'copy', 'paste'}))
    request = struct('action', 'edit', 'item', item);
  end
  nelson.graphics.internal.webFigureAction(nelson.graphics.internal.webGraphicsHandle(f, 'number'), ...
    jsonencode(request));
end
%=============================================================================
function checkSelectAll()
  % Select All takes the visible axes and annotations, not their charts, legends or colorbars
  f = figure('Visible', 'off');
  ax1 = subplot(1, 2, 1);
  h = plot(ax1, 1:10);
  lg = legend(ax1);
  ax2 = subplot(1, 2, 2);
  surf(ax2, peaks(8));
  cb = colorbar(ax2);
  arrow = annotation(f, 'arrow', [0.2 0.4], [0.5 0.6]);
  box = annotation(f, 'textbox', [0.4 0.4 0.1 0.1], 'String', 'box');
  hidden = annotation(f, 'rectangle', [0.1 0.1 0.1 0.1], 'Visible', 'off');
  plotedit(f, 'on');
  n = nelson.graphics.internal.webGraphicsHandle(f, 'number');
  nelson.graphics.internal.webFigureAction(n, jsonencode(struct('action', 'edit', 'item', 'selectall')));
  selected = @(o) strcmp(char(get(o, 'Selected')), 'on');
  assert_istrue(selected(ax1) && selected(ax2) && selected(arrow) && selected(box));
  assert_isfalse(selected(h) || selected(lg) || selected(cb) || selected(hidden));
  assert_isequal(numel(findall(f, 'Selected', 'on')), 4);
  % a selection made before is replaced
  set(h, 'Selected', 'on');
  nelson.graphics.internal.webFigureAction(n, jsonencode(struct('action', 'edit', 'item', 'selectall')));
  assert_isfalse(selected(h));
  % not an undo step
  state = jsondecode(nelson.graphics.internal.webFigureAction(n, jsonencode(struct('action', 'state'))));
  assert_isfalse(state.state.canUndo);
  close(f);
end
%=============================================================================
function checkDeleteUndo()
  % a deletion is an undo step: the objects come back in their place, an axes with
  % its children, title and legend
  f = figure('Visible', 'off');
  ax = axes(f, 'XLim', [0 10], 'YLim', [0 10]);
  hold(ax, 'on');
  line(ax, [2 4], [2 4], 'Color', [1 0 0]);
  h2 = line(ax, [6 8], [6 8], 'Color', [0 1 0]);
  line(ax, [1 9], [5 5], 'Color', [0 0 1]);
  h2.Selected = 'on';
  act(f, 'delete');
  assert_isfalse(isvalid(h2));
  assert_isequal(numel(ax.Children), 2);
  act(f, 'undo');
  assert_isequal(numel(ax.Children), 3);
  assert_isequal(ax.Children(2).Color, [0 1 0]);
  act(f, 'redo');
  assert_isequal(numel(ax.Children), 2);
  act(f, 'undo');
  assert_isequal(numel(findobj(ax, 'Color', [0 1 0])), 1);
  delete(f);

  f = figure('Visible', 'off');
  ax = axes(f);
  plot(ax, 1:3);
  title(ax, 'T');
  legend(ax, 'data', 'Location', 'southwest');
  colorbar(ax, 'Location', 'westoutside');
  ax.Selected = 'on';
  act(f, 'delete');
  assert_istrue(isempty(f.Children));
  act(f, 'undo');
  ax = f.CurrentAxes;
  assert_isequal(ax.Title.String, 'T');
  assert_isequal(numel(ax.Children), 1);
  assert_isequal(ax.Legend.String, {'data'});
  assert_isequal(char(ax.Legend.Location), 'southwest');
  assert_isequal(char(ax.Colorbar.Location), 'westoutside');
  act(f, 'redo');
  assert_istrue(isempty(f.Children));
  act(f, 'undo');
  assert_isequal(numel(findall(f, 'Type', 'legend')), 1);
  % a legend deleted alone comes back for its axes
  ax = f.CurrentAxes;
  set(findall(f, 'Selected', 'on'), 'Selected', 'off');
  ax.Legend.Selected = 'on';
  act(f, 'delete');
  assert_istrue(isempty(ax.Legend));
  act(f, 'undo');
  assert_isequal(ax.Legend.String, {'data'});
  delete(f);
end
%=============================================================================
function checkCopyPaste()
  % copy, cut and paste go through a clipboard shared by the figures; a paste is an
  % undo step and selects what it pasted
  f = figure('Visible', 'off');
  ax = axes(f);
  hold(ax, 'on');
  h1 = line(ax, [2 4], [2 4], 'Color', [1 0 0]);
  h2 = line(ax, [6 8], [6 8], 'Color', [0 1 0]);
  h1.Selected = 'on';
  act(f, 'copy');
  assert_isequal(numel(ax.Children), 2);
  % charts paste in the current axes of another figure, made when it has none
  g = figure('Visible', 'off');
  act(g, 'paste');
  pasted = findall(g, 'Type', 'line');
  assert_isequal(numel(pasted), 1);
  assert_isequal(pasted.Color, [1 0 0]);
  assert_isequal(char(pasted.Selected), 'on');
  act(g, 'undo');
  assert_istrue(isempty(findall(g, 'Type', 'axes')));
  act(g, 'redo');
  assert_isequal(numel(findall(g, 'Type', 'line')), 1);
  delete(g);
  % cut takes the selection away, paste puts it back in the selected axes
  act(f, 'cut');
  assert_isfalse(isvalid(h1));
  assert_isequal(numel(ax.Children), 1);
  ax.Selected = 'on';
  act(f, 'paste');
  assert_isequal(numel(ax.Children), 2);
  assert_isequal(char(ax.Selected), 'off');
  act(f, 'undo');
  act(f, 'undo');
  assert_isequal(numel(ax.Children), 2);
  % an axes is copied with its children into the figure
  set(findall(f, 'Selected', 'on'), 'Selected', 'off');
  ax.Selected = 'on';
  act(f, 'copy');
  act(f, 'paste');
  axesList = findall(f, 'Type', 'axes');
  assert_isequal(numel(axesList), 2);
  assert_isequal(numel(axesList(1).Children), 2);
  % a figure, a legend or nothing selected leaves the clipboard as it is
  set(findall(f, 'Selected', 'on'), 'Selected', 'off');
  act(f, 'copy');
  act(f, 'paste');
  assert_isequal(numel(findall(f, 'Type', 'axes')), 3);
  assert_isequal(char(h2.Type), 'line');
  delete(f);
end
%=============================================================================
function checkChartDrag()
  % a box dragged from a line moves the line by as much in data units, selects it,
  % and is an undo step; from an empty place it selects what it holds
  f = figure('Visible', 'off', 'Position', [100 100 400 300]);
  ax = axes(f, 'XLim', [0 10], 'YLim', [0 10]);
  h = line(ax, [2 4 6], [2 4 6]);
  n = nelson.graphics.internal.webGraphicsHandle(f, 'number');
  [x0, y0] = nelson.graphics.internal.dataToFigurePixels(ax, 4, 4);
  [x1, y1] = nelson.graphics.internal.dataToFigurePixels(ax, 5, 3);
  request = struct('action', 'edit', 'item', 'box', 'box', ...
    [min(x0, x1) max(x0, x1) min(y0, y1) max(y0, y1)], 'press', [x0 y0], ...
    'release', [x1 y1], 'size', [400 300], 'extend', false);
  nelson.graphics.internal.webFigureAction(n, jsonencode(request));
  assert_isapprox(h.XData, [3 5 7], 1e-9);
  assert_isapprox(h.YData, [1 3 5], 1e-9);
  assert_isequal(char(h.Selected), 'on');
  assert_isequal(f.CurrentObject, h);
  nelson.graphics.internal.webFigureAction(n, jsonencode(struct('action', 'undo')));
  assert_isapprox(h.XData, [2 4 6], 1e-12);
  assert_isapprox(h.YData, [2 4 6], 1e-12);
  % the window drags a chart live: 'grab' takes it, each 'drag' step moves it from
  % where it was at the press, 'done' selects it; the drag is one undo step
  set(h, 'Selected', 'off');
  grab = struct('action', 'edit', 'item', 'grab', 'x', x0, 'y', y0, 'size', [400 300]);
  answer = jsondecode(nelson.graphics.internal.webFigureAction(n, jsonencode(grab)));
  assert_isequal(answer.chart, nelson.graphics.internal.webGraphicsHandle(h, 'number'));
  step = struct('action', 'edit', 'item', 'drag', 'press', [x0 y0], ...
    'release', [(x0 + x1) / 2, (y0 + y1) / 2], 'size', [400 300], 'historyGroup', 'chartDrag');
  nelson.graphics.internal.webFigureAction(n, jsonencode(step));
  assert_isapprox(h.XData, [2.5 4.5 6.5], 1e-9);
  assert_isapprox(h.YData, [1.5 3.5 5.5], 1e-9);
  assert_isequal(char(h.Selected), 'off');
  step.release = [x1 y1];
  step.done = true;
  nelson.graphics.internal.webFigureAction(n, jsonencode(step));
  assert_isapprox(h.XData, [3 5 7], 1e-9);
  assert_isapprox(h.YData, [1 3 5], 1e-9);
  assert_isequal(char(h.Selected), 'on');
  assert_isfalse(isappdata(f, 'NelsonEditDrag'));
  nelson.graphics.internal.webFigureAction(n, jsonencode(struct('action', 'undo')));
  assert_isapprox(h.XData, [2 4 6], 1e-12);
  assert_isapprox(h.YData, [2 4 6], 1e-12);
  % nothing to grab on the background, nor with Shift
  grab.x = 2;
  grab.y = 2;
  answer = jsondecode(nelson.graphics.internal.webFigureAction(n, jsonencode(grab)));
  assert_istrue(isempty(answer.chart));
  grab = struct('action', 'edit', 'item', 'grab', 'x', x0, 'y', y0, 'size', [400 300], 'extend', true);
  answer = jsondecode(nelson.graphics.internal.webFigureAction(n, jsonencode(grab)));
  assert_istrue(isempty(answer.chart));
  % Shift keeps a box selection, which leaves the data
  request.extend = true;
  nelson.graphics.internal.webFigureAction(n, jsonencode(request));
  assert_isapprox(h.XData, [2 4 6], 1e-12);
  % a log ruler multiplies the data
  set(ax, 'XScale', 'log', 'XLim', [1 100]);
  [x0, y0] = nelson.graphics.internal.dataToFigurePixels(ax, 4, 4);
  [x1, y1] = nelson.graphics.internal.dataToFigurePixels(ax, 40, 4);
  request = struct('action', 'edit', 'item', 'box', 'box', [x0 x1 y0 y0 + 1], ...
    'press', [x0 y0], 'release', [x1 y1], 'size', [400 300], 'extend', false);
  nelson.graphics.internal.webFigureAction(n, jsonencode(request));
  assert_isapprox(h.XData, [20 40 60], 1e-9);
  % a box from an empty place selects the axes it holds, without moving anything
  set(ax, 'XScale', 'linear', 'XLim', [0 100], 'Units', 'pixels', 'Position', [61 41 260 220]);
  before = h.XData;
  request = struct('action', 'edit', 'item', 'box', 'box', [10 390 10 290], ...
    'press', [10 10], 'release', [390 290], 'size', [400 300], 'extend', false);
  nelson.graphics.internal.webFigureAction(n, jsonencode(request));
  assert_isequal(h.XData, before);
  assert_isequal(char(ax.Selected), 'on');
  % a box dragged from the background of the selected axes moves the axes
  request = struct('action', 'edit', 'item', 'box', 'box', [100 130 100 120], ...
    'press', [100 100], 'release', [130 120], 'size', [400 300], 'extend', false);
  nelson.graphics.internal.webFigureAction(n, jsonencode(request));
  assert_isequal(ax.Position, [91 61 260 220]);
  assert_isequal(h.XData, before);
  nelson.graphics.internal.webFigureAction(n, jsonencode(struct('action', 'undo')));
  assert_isequal(ax.Position, [61 41 260 220]);
  % a 3-D view is not dragged
  ax.Selected = 'off';
  view(ax, 3);
  [x0, y0] = nelson.graphics.internal.dataToFigurePixels(ax, 40, 4);
  request = struct('action', 'edit', 'item', 'box', 'box', [x0 x0 + 30 y0 y0 + 30], ...
    'press', [x0 y0], 'release', [x0 + 30 y0 + 30], 'size', [400 300], 'extend', false);
  nelson.graphics.internal.webFigureAction(n, jsonencode(request));
  assert_isequal(h.XData, before);
  % open selects the object under the point and shows its properties
  view(ax, 2);
  [x0, y0] = nelson.graphics.internal.dataToFigurePixels(ax, 40, 4);
  nelson.graphics.internal.webFigureAction(n, jsonencode(struct('action', 'edit', 'item', 'open', 'x', x0, 'y', y0)));
  assert_isequal(char(h.Selected), 'on');
  assert_isequal(char(ax.Selected), 'off');
  inspect('-close');
  delete(f);
end
%=============================================================================
function checkPlaceAndNudge()
  % a frame dragged on the page moves or resizes its object, an arrow nudges the
  % selection; each is an undo step.
  f = figure('Visible', 'off', 'Position', [100 100 400 300]);
  ax = axes(f, 'Units', 'pixels', 'Position', [61 41 260 220]);
  plot(ax, 1:10);
  lg = legend(ax, 'a');
  t = text(ax, 5, 5, 'hi');
  n = nelson.graphics.internal.webGraphicsHandle(f, 'number');
  request = struct('action', 'edit', 'item', 'place', 'handle', ...
    nelson.graphics.internal.webGraphicsHandle(ax, 'number'), 'box', [80 50 200 150], ...
    'from', [60 40 260 220]);
  nelson.graphics.internal.webFigureAction(n, jsonencode(request));
  assert_isequal(ax.Position, [81 51 200 150]);
  % a legend placed by hand leaves its location
  p = getpixelposition(lg) - [1 1 0 0];
  request = struct('action', 'edit', 'item', 'place', 'handle', ...
    nelson.graphics.internal.webGraphicsHandle(lg, 'number'), 'box', p - [50 50 0 0], 'from', p);
  nelson.graphics.internal.webFigureAction(n, jsonencode(request));
  assert_isequal(char(lg.Location), 'none');
  assert_isapprox(getpixelposition(lg), p + [-49 -49 0 0], 1e-6);
  % a text only moves
  before = t.Position;
  request = struct('action', 'edit', 'item', 'place', 'handle', ...
    nelson.graphics.internal.webGraphicsHandle(t, 'number'), 'box', [20 10 10 10], 'from', [0 0 90 90]);
  nelson.graphics.internal.webFigureAction(n, jsonencode(request));
  t.Units = 'pixels';
  moved = t.Position;
  t.Units = 'data';
  t.Position = before;
  t.Units = 'pixels';
  assert_isapprox(moved - t.Position, [20 10 0], 1e-6);
  t.Units = 'data';
  % the arrows move the selection by a pixel
  ax.Selected = 'on';
  nelson.graphics.internal.webFigureAction(n, jsonencode(struct('action', 'edit', 'item', 'nudge', 'dx', 1, 'dy', -1)));
  assert_isequal(ax.Position, [82 50 200 150]);
  % undo puts back the nudge, then the place of the legend
  nelson.graphics.internal.webFigureAction(n, jsonencode(struct('action', 'undo')));
  assert_isequal(ax.Position, [81 51 200 150]);
  nelson.graphics.internal.webFigureAction(n, jsonencode(struct('action', 'undo')));
  nelson.graphics.internal.webFigureAction(n, jsonencode(struct('action', 'undo')));
  assert_isequal(char(lg.Location), 'northeast');
  delete(f);
  % the page may draw the figure at another size than its Position: boxes are in the
  % drawn pixels, normalized objects follow the drawn size
  f = figure('Visible', 'off', 'Position', [100 100 400 300]);
  ax = axes(f);
  n = nelson.graphics.internal.webGraphicsHandle(f, 'number');
  request = struct('action', 'edit', 'item', 'place', 'handle', ...
    nelson.graphics.internal.webGraphicsHandle(ax, 'number'), 'box', [80 60 400 300], ...
    'from', [104 66 620 489], 'size', [800 600]);
  nelson.graphics.internal.webFigureAction(n, jsonencode(request));
  assert_isapprox(ax.Position, [0.1 0.1 0.5 0.5], 1e-12);
  ax.Selected = 'on';
  nelson.graphics.internal.webFigureAction(n, jsonencode(struct('action', 'edit', 'item', 'nudge', 'dx', 8, ...
    'dy', 0, 'size', [800 600])));
  assert_isapprox(ax.Position, [0.11 0.1 0.5 0.5], 1e-12);
  delete(f);
end
%=============================================================================
function checkStates()
  f = figure('Visible', 'off');
  assert_isfalse(plotedit(f, 'isactive'));
  plotedit(f, 'on');
  assert_istrue(plotedit(f, 'isactive'));
  % another mode ends plot edit, plot edit ends the other modes
  zoom(f, 'on');
  assert_isfalse(plotedit(f, 'isactive'));
  plotedit(f, 'on');
  z = zoom(f);
  assert_isequal(char(z.Enable), 'off');
  plotedit(f);
  assert_isfalse(plotedit(f, 'isactive'));
  plotedit(f, 'toggle');
  assert_istrue(plotedit(f, 'isactive'));
  plotedit(f, 'off');
  assert_isfalse(plotedit(f, 'isactive'));
  % the current figure by default
  figure(f);
  plotedit on
  assert_istrue(plotedit('isactive'));
  plotedit off
  % the mode is read by the page as plotedit
  plotedit(f, 'on');
  modes = nelson.graphics.internal.interactionMode(f);
  assert_isequal(modes.Mode, 'plotedit');
  delete(f);
end
%=============================================================================
function checkErrors()
  f = figure('Visible', 'off');
  assert_checkerror('plotedit(f, ''maybe'')', 'Invalid state for plotedit command.', ...
    'Nelson:plotedit:invalidState');
  assert_checkerror('r = plotedit(f, ''on'');', ...
    'Do not specify an output argument with these input arguments.', ...
    'Nelson:plotedit:outputNotAllowed');
  assert_checkerror('plotedit(f, 3)', 'Invalid state for plotedit command.', ...
    'Nelson:plotedit:invalidState');
  delete(f);
end
%=============================================================================
function [f, ax, h, g, n] = twoLines()
  f = figure('Visible', 'off', 'Position', [100 100 400 300]);
  ax = axes(f, 'Units', 'pixels', 'Position', [51 41 300 200], 'XLim', [0 10], 'YLim', [0 10]);
  h = line(ax, [2 4], [2 4]);
  g = line(ax, [6 8], [6 8]);
  drawnow();
  n = nelson.graphics.internal.webGraphicsHandle(f, 'number');
  nelson.graphics.internal.webFigureAction(n, jsonencode(struct('action', 'mode', 'mode', 'edit')));
end
%=============================================================================
function editAt(n, ax, x, y, extend)
  [px, py] = nelson.graphics.internal.dataToFigurePixels(ax, x, y);
  request = struct('action', 'edit', 'item', 'select', 'x', px, 'y', py, 'extend', extend);
  nelson.graphics.internal.webFigureAction(n, jsonencode(request));
end
%=============================================================================
function checkClickSelection()
  [f, ax, h, g, n] = twoLines();
  assert_istrue(plotedit(f, 'isactive'));
  editAt(n, ax, 3, 3, false);
  assert_isequal(char(h.Selected), 'on');
  assert_isequal(char(g.Selected), 'off');
  assert_isequal(f.CurrentObject, h);
  % a click without Shift replaces the selection
  editAt(n, ax, 7, 7, false);
  assert_isequal(char(h.Selected), 'off');
  assert_isequal(char(g.Selected), 'on');
  % Shift adds, then takes away
  editAt(n, ax, 3, 3, true);
  assert_isequal(char(h.Selected), 'on');
  assert_isequal(char(g.Selected), 'on');
  editAt(n, ax, 7, 7, true);
  assert_isequal(char(g.Selected), 'off');
  % the axes background selects the axes
  editAt(n, ax, 8, 2, false);
  assert_isequal(char(ax.Selected), 'on');
  assert_isequal(char(h.Selected), 'off');
  % the figure background clears the selection
  request = struct('action', 'edit', 'item', 'select', 'x', 10, 'y', 10, 'extend', false);
  nelson.graphics.internal.webFigureAction(n, jsonencode(request));
  assert_isequal(numel(findall(f, 'Selected', 'on')), 0);
  % switching to the inspection tool ends the mode
  nelson.graphics.internal.webFigureAction(n, jsonencode(struct('action', 'mode', 'mode', 'inspect')));
  assert_isfalse(plotedit(f, 'isactive'));
  delete(f);
end
%=============================================================================
function checkBoxSelection()
  [f, ax, h, g, n] = twoLines();
  % a box around the first line only
  request = struct('action', 'edit', 'item', 'box', 'box', [50 200 40 140], 'extend', false);
  nelson.graphics.internal.webFigureAction(n, jsonencode(request));
  assert_isequal(char(h.Selected), 'on');
  assert_isequal(char(g.Selected), 'off');
  assert_isequal(char(ax.Selected), 'off');
  % a box around the whole figure takes the axes and both lines
  request.box = [0 400 0 300];
  nelson.graphics.internal.webFigureAction(n, jsonencode(request));
  assert_isequal(char(h.Selected), 'on');
  assert_isequal(char(g.Selected), 'on');
  assert_isequal(char(ax.Selected), 'on');
  % with Shift, a box around the first line takes it away
  request.box = [50 200 40 140];
  request.extend = true;
  nelson.graphics.internal.webFigureAction(n, jsonencode(request));
  assert_isequal(char(h.Selected), 'off');
  assert_isequal(char(g.Selected), 'on');
  delete(f);
end
%=============================================================================
function checkDelete()
  [f, ax, h, g, n] = twoLines();
  editAt(n, ax, 3, 3, false);
  nelson.graphics.internal.webFigureAction(n, jsonencode(struct('action', 'edit', 'item', 'delete')));
  assert_isfalse(isvalid(h));
  assert_istrue(isvalid(g));
  assert_istrue(isvalid(ax));
  assert_checkerror(['nelson.graphics.internal.webFigureAction(', ...
    'n, jsonencode(struct(''action'', ''edit'', ''item'', ''none'')))'], ...
    'Unknown plot edit action.', 'Nelson:graphics:unknownEditAction');
  delete(f);
end
%=============================================================================
function n = selectionMarkers(f)
  % the round markers of the selection: gray polygons drawn over everything
  frame = nelson.graphics.internal.webDisplayList(f);
  top = strfind(frame, '"topLayer"');
  if isempty(top)
    n = 0;
    return;
  end
  n = numel(strfind(frame(top(1):end), '"fill":"rgba(211,211,211,1.000000)"'));
end
%=============================================================================
function checkMarkerRules()
  f = figure('Visible', 'off');
  ax = axes(f);
  % a marker on each point, up to 16 points
  h = plot(ax, 1:10);
  h.Selected = 'on';
  assert_isequal(selectionMarkers(f), 10);
  delete(h);
  % 16 markers spread over a longer line
  h = plot(ax, linspace(0, 1, 1000));
  h.Selected = 'on';
  assert_isequal(selectionMarkers(f), 16);
  delete(h);
  % the corners of the box of the points of a scatter
  h = scatter(ax, 1:8, [3 1 4 1 5 9 2 6]);
  h.Selected = 'on';
  assert_isequal(selectionMarkers(f), 4);
  delete(h);
  % a surface: its first, middle and last rows and columns
  h = surf(ax, peaks(20));
  h.Selected = 'on';
  assert_isequal(selectionMarkers(f), 9);
  delete(h);
  h = surf(ax, magic(3));
  h.Selected = 'on';
  assert_isequal(selectionMarkers(f), 9);
  delete(h);
  h = surf(ax, [1 2; 3 4]);
  h.Selected = 'on';
  assert_isequal(selectionMarkers(f), 4);
  delete(h);
  h = surf(ax, 1:30, 1:3, rand(3, 30));
  h.Selected = 'on';
  assert_isequal(selectionMarkers(f), 9);
  delete(h);
  view(ax, 2);
  % the top and the base of each bar
  h = bar(ax, [3 5 2 4]);
  h.Selected = 'on';
  assert_isequal(selectionMarkers(f), 8);
  delete(h);
  % the charts and axes of a ui container: marked where the container draws them
  p = uipanel(f, 'Units', 'pixels', 'Position', [40 30 300 200]);
  pax = axes(p, 'Units', 'pixels', 'Position', [30 20 200 150]);
  h = line(pax, [1 3], [1 3]);
  h.Selected = 'on';
  assert_isequal(selectionMarkers(f), 2);
  pax.Selected = 'on';
  list = jsondecode(nelson.graphics.internal.webDisplayList(f));
  frames = list.selectionFrames;
  if iscell(frames)
    frames = [frames{:}];
  end
  box = frames([frames.handle] == nelson.graphics.internal.webGraphicsHandle(pax, 'number')).box;
  % [left top width height] from the top left of the figure: the panel moves the axes
  where = getpixelposition(pax, true);
  assert_isapprox(box', [where(1) - 1, list.height - (where(2) - 1) - where(4), 200, 150], 1e-9);
  delete(p);
  % a text gets a frame, no marker
  h = text(ax, 0.3, 0.5, 'text');
  h.Selected = 'on';
  assert_isequal(selectionMarkers(f), 0);
  frame = nelson.graphics.internal.webDisplayList(f);
  assert_istrue(contains(frame, '"topLayer"'));
  h.SelectionHighlight = 'off';
  assert_isfalse(contains(nelson.graphics.internal.webDisplayList(f), '"topLayer"'));
  delete(f);
end
%=============================================================================
function checkPloteditSelection()
  % turning the mode on selects the current axes, turning it off deselects what
  % the mode selected and keeps what was selected otherwise
  f = figure('Visible', 'off');
  ax = axes(f);
  h = plot(ax, 1:5);
  plotedit(f, 'on');
  assert_isequal(char(ax.Selected), 'on');
  assert_isequal(char(h.Selected), 'off');
  assert_isequal(f.CurrentObject, ax);
  h.Selected = 'on';
  plotedit(f, 'off');
  assert_isequal(char(ax.Selected), 'off');
  assert_isequal(char(h.Selected), 'on');
  delete(f);
end
%=============================================================================
function checkAxesHandles()
  f = figure('Visible', 'off', 'Position', [100 100 400 300]);
  ax = axes(f, 'Units', 'pixels', 'Position', [51 41 300 200]);
  drawnow();
  before = nelson.graphics.internal.webDisplayList(f);
  ax.Selected = 'on';
  selected = nelson.graphics.internal.webDisplayList(f);
  assert_istrue(numel(selected) > numel(before));
  % SelectionHighlight 'off' draws no handles
  ax.SelectionHighlight = 'off';
  hidden = nelson.graphics.internal.webDisplayList(f);
  ax.Selected = 'off';
  assert_isequal(numel(hidden), numel(nelson.graphics.internal.webDisplayList(f)));
  delete(f);
end
%=============================================================================
