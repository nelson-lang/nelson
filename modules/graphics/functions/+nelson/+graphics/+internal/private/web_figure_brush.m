%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function text = web_figure_brush(f, ax, request)
  % Brushing from the page. A box ('region') or a click ('point') marks points of the
  % charts of an axes; with Shift, the points it covers change state, the brushed ones
  % leaving the brush and the others joining it; 'clear' takes every mark of the
  % figure away; 'remove', 'removeunbrushed' and 'nan' edit the data of the brushed
  % charts, then clear their marks; 'export' puts the brushed points in a variable of
  % the base workspace; 'copy' returns them as the text the clipboard takes.
  text = '';
  switch request.mode
    case {'region', 'point'}
      brushGesture(f, ax, request);
    case 'clear'
      clearBrushing(brushableCharts(f));
      linkDataBrush(f);
    case 'export'
      exportBrushed(brushableCharts(f));
    case 'copy'
      text = brushedText(f);
    case {'remove', 'removeunbrushed', 'nan'}
      editBrushedData(brushableCharts(f), request.mode);
      % linked charts write the edit back to their workspace variables
      if nelson.graphics.internal.linkDataEnabled(f)
        linkDataWriteBack(f);
      end
    otherwise
      error('Nelson:graphics:invalidBrushMode', _('Unknown brushing mode.'));
  end
end
%=============================================================================
function brushGesture(f, ax, request)
  % the callbacks of the brush run around the gesture; without Shift, the gesture
  % replaces whatever the figure had brushed
  manager = BrushObject.forFigure(f);
  % a press the ButtonDownFilter takes goes to the object under it
  if isfield(request, 'pressX') && isfield(request, 'pressY') && ...
      modeButtonDownFilter(f, manager.ButtonDownFilter, [request.pressX, request.pressY])
    return;
  end
  % BrushSupported 'off': the gesture leaves that axes, and the rest of the figure, as they are
  if ~brushSupported(ax)
    return;
  end
  runModeCallback(manager.ActionPreCallback, f, struct('Axes', ax));
  extend = isfield(request, 'extend') && isequal(request.extend, true);
  if ~extend
    clearBrushing(brushableCharts(f));
  end
  if strcmp(request.mode, 'region')
    brushRegion(ax, request, manager.Color, extend);
  else
    brushPoint(f, request, manager.Color, extend);
  end
  linkDataBrush(f);
  runModeCallback(manager.ActionPostCallback, f, struct('Axes', ax));
end
%=============================================================================
function brushRegion(ax, request, color, extend)
  % in a 2-D view the box is a range of data; in 3-D it takes the points drawn inside
  % it, at any depth
  charts = brushableCharts(ax);
  if is2D(ax)
    xRange = regionRange(ax, 'X', request.regionXFrac);
    yRange = regionRange(ax, 'Y', 1 - flip(request.regionYFrac(:)'));
    for k = 1:numel(charts)
      [x, y] = chartPoints(charts(k));
      inside = x >= xRange(1) & x <= xRange(2) & y >= yRange(1) & y <= yRange(2);
      markBrushed(charts(k), inside, color, extend);
    end
  elseif isfield(request, 'regionPx')
    box = double(request.regionPx(:)');
    for k = 1:numel(charts)
      [x, y] = chartPoints(charts(k));
      z = chartDepths(charts(k), size(x));
      [px, py] = nelson.graphics.internal.dataToFigurePixels(ax, x, y, z);
      inside = px >= box(1) & px <= box(2) & py >= box(3) & py <= box(4);
      markBrushed(charts(k), inside, color, extend);
    end
  end
end
%=============================================================================
function z = chartDepths(chart, shape)
  % the z of every point, 0 for a chart drawn in a plane
  z = zeros(shape);
  if isprop(chart, 'ZData')
    data = double(get(chart, 'ZData'));
    if numel(data) == prod(shape)
      z = reshape(data, shape);
    end
  end
end
%=============================================================================
function range = regionRange(ax, dimension, fractions)
  % the data interval of a box side, given as fractions of the axes rectangle
  limits = get(ax, [dimension, 'Lim']);
  logarithmic = strcmp(get(ax, [dimension, 'Scale']), 'log');
  if logarithmic
    limits = log10(limits);
  end
  along = min(max(double(fractions), 0), 1);
  if strcmp(get(ax, [dimension, 'Dir']), 'reverse')
    along = 1 - along;
  end
  range = sort(limits(1) + along * (limits(2) - limits(1)));
  if logarithmic
    range = 10 .^ range;
  end
end
%=============================================================================
function brushPoint(f, request, color, extend)
  % the point nearest the click, the next vertex when the click is past mid-segment
  point = jsondecode(nelson.graphics.internal.webFigurePick(f, request.x, request.y));
  if ~isfield(point, 'found') || ~point.found
    return;
  end
  target = nelson.graphics.internal.webGraphicsHandle(point.objectHandle, 'object');
  if ~isgraphics(target) || ~isprop(target, 'BrushData') || ~brushSupported(ancestor(target, 'axes'))
    return;
  end
  index = point.index + (isfield(point, 'fraction') && point.fraction > 0.5);
  [x, ~] = chartPoints(target);
  marked = false(size(x));
  marked(min(index, numel(marked))) = true;
  markBrushed(target, marked, color, extend);
end
%=============================================================================
function charts = brushableCharts(parent)
  charts = findall(parent, '-property', 'BrushData');
  charts = charts(isgraphics(charts));
end
%=============================================================================
function [x, y] = chartPoints(chart)
  % the x and y of every point of a chart, shaped as its data
  y = double(get(chart, 'YData'));
  x = double(get(chart, 'XData'));
  if isgraphics(chart, 'surface')
    if isvector(x) && isvector(y) && ~isequal(size(x), size(get(chart, 'ZData')))
      [x, y] = meshgrid(x, y);
    end
  elseif isempty(x)
    x = 1:numel(y);
  end
  if ~isequal(size(x), size(y)) && numel(x) == numel(y)
    x = reshape(x, size(y));
  end
end
%=============================================================================
function markBrushed(chart, marked, color, extend)
  % marks points of a chart, drawn in the color of the brush; with extend, the marked
  % points change state and the others keep theirs
  if ~any(marked(:))
    return;
  end
  brushed = marked;
  if extend
    brushed = xor(marked, brushedOf(chart, size(marked)));
  end
  set(chart, 'BrushData', uint8(brushed), 'BrushColor', color);
end
%=============================================================================
function brushed = brushedOf(chart, shape)
  % the marks of a chart as a logical array of the given shape
  brushed = false(shape);
  data = get(chart, 'BrushData');
  n = min(numel(data), prod(shape));
  brushed(1:n) = data(1:n) ~= 0;
end
%=============================================================================
function clearBrushing(charts)
  for k = 1:numel(charts)
    if ~isempty(get(charts(k), 'BrushData'))
      set(charts(k), 'BrushData', []);
    end
  end
end
%=============================================================================
function editBrushedData(charts, mode)
  for k = 1:numel(charts)
    chart = charts(k);
    brushed = brushedOf(chart, size(get(chart, dataName(chart))));
    if ~any(brushed(:))
      continue;
    end
    if strcmp(mode, 'removeunbrushed')
      brushed = ~brushed;
    end
    set(chart, 'BrushData', []);
    if ~strcmp(mode, 'nan') && removable(chart)
      removePoints(chart, brushed);
    else
      hidePoints(chart, brushed);
    end
  end
end
%=============================================================================
function name = dataName(chart)
  % the coordinate a chart is drawn from: its z values when it has some
  name = 'YData';
  if isprop(chart, 'ZData') && ~isempty(get(chart, 'ZData'))
    name = 'ZData';
  end
end
%=============================================================================
function tf = removable(chart)
  % points can be taken out of a series of single values, not out of a grid
  tf = any(strcmp(get(chart, 'Type'), {'line', 'scatter', 'stem', 'stair'})) && ...
    isvector(get(chart, 'YData'));
end
%=============================================================================
function removePoints(chart, removed)
  % every per-point property of the chart loses the removed points
  kept = ~removed(:)';
  names = {'XData', 'YData', 'ZData', 'SizeData', 'CData'};
  names = names(cellfun(@(name) isprop(chart, name), names));
  args = cell(2, numel(names));
  for k = 1:numel(names)
    args(:, k) = {names{k}; keptRows(get(chart, names{k}), kept, strcmp(names{k}, 'CData'))};
  end
  args = args(:, ~cellfun(@(value) isequal(value, false), args(2, :)));
  set(chart, args{:});
end
%=============================================================================
function value = keptRows(value, kept, isColor)
  % the kept points of one value per point (a vector, or one color row per point);
  % false for a value shared by every point, as an RGB triplet is
  n = numel(kept);
  if isColor && size(value, 1) == n && size(value, 2) == 3
    value = value(kept, :);
  elseif isvector(value) && numel(value) == n && ~(isColor && isequal(size(value), [1 3]))
    value = value(kept);
  else
    value = false;
  end
end
%=============================================================================
function hidePoints(chart, hidden)
  % brushed values become NaN, in the coordinate a chart is drawn from
  name = dataName(chart);
  value = double(get(chart, name));
  value(hidden) = NaN;
  set(chart, name, value);
end
%=============================================================================
function linkDataWriteBack(f)
  % a chart whose sources are variable names puts its edited data in them
  charts = brushableCharts(f);
  for k = 1:numel(charts)
    for name = {'XData', 'YData', 'ZData'}
      source = [name{1}, 'Source'];
      if isprop(charts(k), source)
        variable = strtrim(char(get(charts(k), source)));
        if isvarname(variable)
          assignin('base', variable, get(charts(k), name{1}));
        end
      end
    end
  end
end
%=============================================================================
function exportBrushed(charts)
  % the brushed points of each chart as rows [x y] (or [x y z]); one chart gives a
  % matrix, several a cell array, in brushedData (brushedData1, ... when taken)
  values = {};
  for k = 1:numel(charts)
    chart = charts(k);
    [x, y] = chartPoints(chart);
    brushed = brushedOf(chart, size(y));
    if ~any(brushed(:))
      continue;
    end
    columns = [reshape(x(brushed), [], 1), reshape(y(brushed), [], 1)];
    if isprop(chart, 'ZData') && ~isempty(get(chart, 'ZData'))
      z = chartDepths(chart, size(y));
      columns = [columns, reshape(z(brushed), [], 1)]; %#ok<AGROW>
    end
    values{end + 1, 1} = columns; %#ok<AGROW>
  end
  if isempty(values)
    return;
  end
  if isscalar(values)
    values = values{1};
  end
  name = 'brushedData';
  suffix = 0;
  while evalin('base', sprintf('exist(''%s'', ''var'')', name))
    suffix = suffix + 1;
    name = sprintf('brushedData%d', suffix);
  end
  assignin('base', name, values);
end
%=============================================================================
function text = brushedText(f)
  % the brushed points of one chart, the current object when it has some, else the
  % first brushed: a row per point, x, y (and z) separated by tabs; for a surface,
  % its X, Y and Z on the rows and columns that hold a brushed point
  text = '';
  charts = brushableCharts(f);
  current = get(f, 'CurrentObject');
  chosen = [];
  for k = 1:numel(charts)
    [~, y] = chartPoints(charts(k));
    if any(reshape(brushedOf(charts(k), size(y)), 1, []))
      if isempty(chosen) || (~isempty(current) && isequal(charts(k), current))
        chosen = charts(k);
      end
    end
  end
  if isempty(chosen)
    return;
  end
  [x, y] = chartPoints(chosen);
  brushed = brushedOf(chosen, size(y));
  if isgraphics(chosen, 'surface')
    rows = any(brushed, 2);
    columns = any(brushed, 1);
    z = double(get(chosen, 'ZData'));
    values = [x(rows, columns); y(rows, columns); z(rows, columns)];
  else
    values = [reshape(x(brushed), [], 1), reshape(y(brushed), [], 1)];
    if isprop(chosen, 'ZData') && ~isempty(get(chosen, 'ZData'))
      z = chartDepths(chosen, size(y));
      values = [values, reshape(z(brushed), [], 1)];
    end
  end
  lines = cell(size(values, 1), 1);
  for r = 1:size(values, 1)
    % 15 significant digits; a negative zero is written 0
    lines{r} = strjoin(arrayfun(@(v) sprintf('%.15g', v + 0), values(r, :), ...
      'UniformOutput', false), sprintf('\t'));
  end
  text = strjoin(lines, newline);
end
%=============================================================================
function tf = brushSupported(ax)
  tf = true;
  if isempty(ax) || ~isgraphics(ax) || ~isprop(ax, 'InteractionOptions')
    return;
  end
  options = get(ax, 'InteractionOptions');
  if isprop(options, 'BrushSupported')
    tf = strcmp(char(options.BrushSupported), 'on');
  end
end
%=============================================================================
