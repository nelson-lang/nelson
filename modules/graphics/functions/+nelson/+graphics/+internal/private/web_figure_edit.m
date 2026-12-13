%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function record = web_figure_edit(f, request)
  % The plot edit mode from the page. 'select' takes the object under a click (x, y
  % in figure pixels from the bottom left), 'box' the objects drawn inside a box
  % ([x0 x1 y0 y1]); with extend, the objects taken change state and the others
  % keep theirs, without it they replace the selection. 'delete', 'cut', 'copy' and
  % 'paste' act on the selection and the clipboard (web_figure_edit_clipboard); the
  % history record of what they took away or added is returned. A box dragged
  % ('press' and 'release', the points the drag went from and to) from a chart of a
  % 2-D axes moves that chart by as much in data units and selects it; from a
  % selected axes, legend, colorbar, text or annotation, it moves it; from elsewhere,
  % it selects what the box holds. 'open' selects the object under (x, y) and shows
  % its properties. 'place' gives the object of a selection frame (handle) the
  % box [left bottom width height] in figure pixels its frame was dragged to from
  % 'from'; a text only moves. 'nudge' moves the selected axes, legends, colorbars,
  % texts and annotations by dx, dy pixels. Boxes are in the pixels of the figure
  % the page draws, of size 'size': the page may draw a figure at another size than
  % its Position, objects in normalized units then follow the drawn size. 'menuop'
  % applies an entry of the context menu (web_figure_edit_menu). 'grab' takes the
  % chart of a 2-D axes under a press (x, y) and returns struct('chart', it), empty
  % without one; 'drag' then moves that chart from its data at the press by the drag
  % from 'press' to 'release', live, and 'done' ends the drag and selects it.
  % 'selectall' selects the visible axes and annotations of the figure.
  record = [];
  extend = isfield(request, 'extend') && isequal(request.extend, true);
  switch request.item
    case {'delete', 'cut', 'copy', 'paste'}
      [record, taken] = web_figure_edit_clipboard(f, request.item);
      if ~isempty(taken)
        selectObjects(f, taken, false);
      end
    case 'select'
      selectObjects(f, objectUnder(f, [request.x, request.y]), extend);
    case 'box'
      dragBox(f, request, extend, drawnSize(f, request));
    case 'selectall'
      selectObjects(f, axesAndAnnotations(f), false);
    case 'open'
      target = objectUnder(f, [request.x, request.y]);
      selectObjects(f, target, false);
      if isempty(target)
        target = f;
      end
      inspect(target);
    case 'place'
      target = nelson.graphics.internal.webGraphicsHandle(request.handle, 'object');
      if isgraphics(target)
        placeObject(target, double(request.box(:)'), double(request.from(:)'), ...
          drawnSize(f, request));
      end
    case 'nudge'
      nudgeSelection(f, [request.dx, request.dy], drawnSize(f, request));
    case 'menuop'
      record = web_figure_edit_menu(f, request);
    case 'grab'
      record = struct('chart', []);
      under = gobjects(0);
      if ~extend
        under = objectUnder(f, [request.x, request.y]);
      end
      if isMovableChart(under)
        setappdata(f, 'NelsonEditDrag', struct('chart', under, ...
          'XData', {get(under, 'XData')}, 'YData', {get(under, 'YData')}));
        record.chart = under;
      elseif isappdata(f, 'NelsonEditDrag')
        rmappdata(f, 'NelsonEditDrag');
      end
    case 'drag'
      if isappdata(f, 'NelsonEditDrag')
        grab = getappdata(f, 'NelsonEditDrag');
        if isgraphics(grab.chart)
          moveChart(grab.chart, double(request.press(:)'), double(request.release(:)'), ...
            grab.XData, grab.YData);
          if isfield(request, 'done') && isequal(request.done, true)
            selectObjects(f, grab.chart, false);
          end
        end
        if isfield(request, 'done') && isequal(request.done, true)
          rmappdata(f, 'NelsonEditDrag');
        end
      end
    otherwise
      error('Nelson:graphics:unknownEditAction', 'Unknown plot edit action.');
  end
end
%=============================================================================
function taken = objectUnder(f, point)
  % the object under a point, none on the figure background
  taken = hittest(f, point);
  if isequal(taken, f)
    taken = gobjects(0);
  end
end
%=============================================================================
function dragBox(f, request, extend, drawn)
  under = gobjects(0);
  if ~extend && isfield(request, 'press') && isfield(request, 'release')
    press = double(request.press(:)');
    move = double(request.release(:)') - press;
    under = objectUnder(f, press);
  end
  if isMovableChart(under)
    moveChart(under, press, press + move);
    selectObjects(f, under, false);
  elseif isMovable(under) && strcmp(char(get(under, 'Selected')), 'on')
    box = movableBox(under, drawn);
    placeObject(under, box + [move, 0, 0], box, drawn);
  else
    selectObjects(f, objectsInside(f, double(request.box(:)'), drawn), extend);
  end
end
%=============================================================================
function tf = isMovableChart(object)
  % a chart of numeric data in a 2-D cartesian axes; lines and surfaces made by line() and
  % surface() cannot be brushed but move as well
  tf = ~isempty(object) && isgraphics(object) && ...
    (isprop(object, 'BrushData') || isgraphics(object, 'line') || isgraphics(object, 'surface')) && ...
    isprop(object, 'XData') && isprop(object, 'YData') && ...
    isnumeric(get(object, 'XData')) && isnumeric(get(object, 'YData'));
  if tf
    ax = ancestor(object, 'axes');
    tf = ~isempty(ax) && isequal(get(ax, 'View'), [0 90]);
  end
end
%=============================================================================
function moveChart(chart, press, release, xData, yData)
  % moves the data of a chart (or xData, yData) by the drag from press to release
  % (figure pixels): a linear ruler adds the step, a log ruler multiplies by it
  if nargin < 4
    xData = get(chart, 'XData');
    yData = get(chart, 'YData');
  end
  ax = ancestor(chart, 'axes');
  xlim = double(get(ax, 'XLim'));
  ylim = double(get(ax, 'YLim'));
  [x0, y0] = nelson.graphics.internal.dataToFigurePixels(ax, xlim(1), ylim(1));
  [x1, y1] = nelson.graphics.internal.dataToFigurePixels(ax, xlim(2), ylim(2));
  move = release - press;
  set(chart, 'XData', movedData(xData, xlim, move(1) / (x1 - x0), ...
    strcmp(char(get(ax, 'XScale')), 'log')));
  set(chart, 'YData', movedData(yData, ylim, move(2) / (y1 - y0), ...
    strcmp(char(get(ax, 'YScale')), 'log')));
end
%=============================================================================
function data = movedData(data, limits, fraction, logScale)
  % data moved by a fraction of the span of the limits
  if ~isfinite(fraction) || fraction == 0
    return;
  end
  if logScale
    data = data .* (limits(2) / limits(1)) .^ fraction;
  else
    data = data + fraction * (limits(2) - limits(1));
  end
end
%=============================================================================
function nudgeSelection(f, move, drawn)
  moved = findall(f, 'Selected', 'on');
  for k = 1:numel(moved)
    if isMovable(moved(k))
      box = movableBox(moved(k), drawn);
      placeObject(moved(k), box + [move, 0, 0], box, drawn);
    end
  end
end
%=============================================================================
function tf = isMovable(object)
  tf = ~isempty(object) && isgraphics(object) && any(strcmp(get(object, 'Type'), ...
    {'axes', 'legend', 'colorbar', 'text', 'lineshape', 'arrowshape', ...
    'doubleendarrowshape', 'textarrowshape', 'rectangleshape', 'ellipseshape', ...
    'textboxshape'}));
end
%=============================================================================
function drawn = drawnSize(f, request)
  % the drawn of the figure the page draws, its Position when the page did not say
  if isfield(request, 'size') && numel(request.size) == 2 && all(request.size > 0)
    drawn = double(request.size(:)');
  else
    position = getpixelposition(f);
    drawn = position(3:4);
  end
end
%=============================================================================
function box = movableBox(object, drawn)
  % the box of an object in drawn pixels from the bottom left, zero based
  if isgraphics(object, 'text')
    box = [0, 0, 0, 0];
  else
    box = drawnBox(object, drawn);
  end
end
%=============================================================================
function box = drawnBox(object, drawn)
  % [left bottom width height] of an object in the pixels of the drawn figure: normalized
  % units follow the drawn box of the parent, the others are pixels
  origin = parentBox(object, drawn);
  units = char(get(object, 'Units'));
  position = double(get(object, 'Position'));
  if strcmp(units, 'normalized')
    box = [origin(1:2) + position(1:2) .* origin(3:4), position(3:4) .* origin(3:4)];
  else
    set(object, 'Units', 'pixels');
    pixels = double(get(object, 'Position'));
    set(object, 'Units', units);
    box = [origin(1:2) + pixels(1:2) - 1, pixels(3:4)];
  end
end
%=============================================================================
function placeDrawn(object, box, drawn)
  origin = parentBox(object, drawn);
  units = char(get(object, 'Units'));
  inside = [box(1:2) - origin(1:2), box(3:4)];
  if strcmp(units, 'normalized')
    set(object, 'Position', [inside(1:2) ./ origin(3:4), inside(3:4) ./ origin(3:4)]);
  else
    set(object, 'Units', 'pixels');
    set(object, 'Position', [inside(1:2) + 1, inside(3:4)]);
    set(object, 'Units', units);
  end
end
%=============================================================================
function origin = parentBox(object, drawn)
  parent = get(object, 'Parent');
  if isgraphics(parent, 'figure') || ~isprop(parent, 'Position') || ~isprop(parent, 'Units')
    origin = [0, 0, drawn];
  else
    origin = drawnBox(parent, drawn);
  end
end
%=============================================================================
function placeObject(object, box, from, drawn)
  if isgraphics(object, 'text')
    % a text moves by the move of its frame
    units = get(object, 'Units');
    set(object, 'Units', 'pixels');
    set(object, 'Position', get(object, 'Position') + [box(1:2) - from(1:2), 0]);
    set(object, 'Units', units);
    return;
  end
  box(3:4) = max(box(3:4), 1);
  placeDrawn(object, box, drawn);
end
%=============================================================================
function selectObjects(f, taken, extend)
  if extend
    for k = 1:numel(taken)
      states = {'on', 'off'};
      set(taken(k), 'Selected', states{1 + strcmp(char(get(taken(k), 'Selected')), 'on')});
    end
  else
    selected = findall(f, 'Selected', 'on');
    for k = 1:numel(selected)
      if ~any(arrayfun(@(o) o == selected(k), taken))
        set(selected(k), 'Selected', 'off');
      end
    end
    set(taken, 'Selected', 'on');
  end
  if ~isempty(taken)
    set(f, 'CurrentObject', taken(end));
  end
  recordSelection(f, taken);
end
%=============================================================================
function taken = axesAndAnnotations(f)
  % the visible axes and annotations of the figure
  types = {'axes', 'textboxshape', 'rectangleshape', 'ellipseshape', 'lineshape', ...
    'arrowshape', 'doubleendarrowshape', 'textarrowshape'};
  found = cell(1, numel(types));
  for k = 1:numel(types)
    found{k} = reshape(findall(f, 'Type', types{k}, 'Visible', 'on'), 1, []);
  end
  taken = [found{:}];
end
%=============================================================================
function recordSelection(f, taken)
  % the objects the mode selected, which turning it off deselects
  recorded = gobjects(0);
  if isappdata(f, 'PlotEditSelection')
    recorded = getappdata(f, 'PlotEditSelection');
  end
  recorded = [recorded(:); taken(:)];
  recorded = recorded(isgraphics(recorded));
  if ~isempty(recorded)
    recorded = recorded(strcmp(get(recorded, 'Selected'), 'on'));
  end
  setappdata(f, 'PlotEditSelection', recorded);
end
%=============================================================================
function taken = objectsInside(f, box, drawn)
  % the axes, legends, colorbars and annotations whose box is inside, and the charts
  % and texts of the axes all drawn inside
  taken = gobjects(0);
  frames = [findall(f, 'Type', 'axes'); findall(f, 'Type', 'legend'); ...
    findall(f, 'Type', 'colorbar'); findall(f, '-property', 'Position', 'Type', 'textboxshape'); ...
    findall(f, 'Type', 'rectangleshape'); findall(f, 'Type', 'ellipseshape'); ...
    findall(f, 'Type', 'lineshape'); findall(f, 'Type', 'arrowshape'); ...
    findall(f, 'Type', 'doubleendarrowshape'); findall(f, 'Type', 'textarrowshape')];
  for k = 1:numel(frames)
    if strcmp(char(get(frames(k), 'Visible')), 'on') && pixelBoxInside(drawnBox(frames(k), drawn), box)
      taken(end + 1) = frames(k); %#ok<AGROW>
    end
  end
  axesList = findall(f, 'Type', 'axes');
  for k = 1:numel(axesList)
    charts = allchild(axesList(k));
    for j = 1:numel(charts)
      if chartInside(axesList(k), charts(j), box)
        taken(end + 1) = charts(j); %#ok<AGROW>
      end
    end
  end
end
%=============================================================================
function [x, y, z] = chartPoints(chart)
  % the points of a text or a chart with x and y data; empty for other objects
  [x, y, z] = deal([]);
  if isgraphics(chart, 'text')
    position = get(chart, 'Position');
    [x, y, z] = deal(position(1), position(2), position(3));
  elseif isprop(chart, 'XData') && isprop(chart, 'YData')
    y = double(get(chart, 'YData'));
    x = double(get(chart, 'XData'));
    if isempty(x)
      x = 1:numel(y);
    end
    z = zeros(size(y));
    if isprop(chart, 'ZData') && numel(get(chart, 'ZData')) == numel(y)
      z = double(get(chart, 'ZData'));
    end
    if numel(x) ~= numel(y)
      [x, y, z] = deal([]);
    end
  end
end
%=============================================================================
function tf = pixelBoxInside(position, box)
  % position [left bottom width height] inside box [x0 x1 y0 y1]
  tf = position(1) >= box(1) && position(1) + position(3) <= box(2) && ...
    position(2) >= box(3) && position(2) + position(4) <= box(4);
end
%=============================================================================
function tf = chartInside(ax, chart, box)
  tf = false;
  if ~strcmp(char(get(chart, 'Visible')), 'on')
    return;
  end
  [x, y, z] = chartPoints(chart);
  if isempty(x)
    return;
  end
  [px, py] = nelson.graphics.internal.dataToFigurePixels(ax, x(:)', y(:)', z(:)');
  drawn = isfinite(px) & isfinite(py);
  tf = any(drawn) && all(px(drawn) >= box(1) & px(drawn) <= box(2) & ...
    py(drawn) >= box(3) & py(drawn) <= box(4));
end
%=============================================================================
