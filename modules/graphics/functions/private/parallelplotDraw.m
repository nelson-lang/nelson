%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function parallelplotDraw(group, colorGiven, ax, layoutOnly)
  % Draws a parallel coordinates chart from its live properties, replacing
  % what an earlier draw left in the chart. ax is the host axes, kept in the
  % chart state: the Parent of the chart reports the container of that axes.
  % layoutOnly: drawn for a new size, the chart changes nothing else.
  previous = group.UserData;
  if nargin < 4
    layoutOnly = false;
  end
  if nargin < 3
    ax = [];
  end
  if nargin < 2
    colorGiven = [];
  end
  ax = hostAxes(previous, ax);
  if isempty(ax)
    return
  end
  colorGiven = colorWasGiven(group, previous, colorGiven);
  syncGroupData(group, previous);
  opts = chartOptions(group, colorGiven);
  opts.AxesPixels = axesPixelSize(ax);
  data = drawnColumns(group);
  opts.Categories = coordinateCategories(group, size(group.Data, 2), group.CoordinateData);
  if updateInPlace(group, ax, previous, opts) || layoutOnly
    return
  end
  old = group.Children;
  if ~isempty(old)
    delete(old);
  end
  [normalized, limits, placement] = chartRows(data, opts);
  yLimits = chartYLimits(normalized);
  prepareParallelAxes(ax, size(data, 2), opts);
  dataHandles = drawParallelRows(group, ax, normalized, opts);
  [legendHandle, roomChanged] = updateParallelLegend(group, ax, dataHandles, opts);
  if roomChanged
    % the room of the legend narrows the chart: its rulers are drawn for the new width
    opts.AxesPixels = axesPixelSize(ax);
  end
  [axisHandles, tickHandles] = drawCoordinateAxes(group, ax, limits, yLimits, opts, placement);
  placeRulersFirst(group, axisHandles, tickHandles);
  labelHandles = gobjects(1, 0);
  baselineHandle = ax.XAxis;
  chartLabelHandles = drawChartLabels(group, ax, opts);
  applyParallelAxesState(ax, size(data, 2), yLimits, opts);
  state = struct();
  state.ChartType = 'parallelplot';
  state.Axes = ax;
  state.Data = data;
  state.NormalizedData = normalized;
  state.DataLimits = limits;
  state.Placement = placement;
  state.CoordinateTickLabels = opts.CoordinateTickLabels;
  state.GroupData = opts.GroupData;
  state.DataNormalization = opts.DataNormalization;
  state.DataHandles = dataHandles;
  state.AxisHandles = axisHandles;
  state.BaselineHandle = baselineHandle;
  state.LabelHandles = labelHandles;
  state.TickHandles = tickHandles;
  state.Legend = legendHandle;
  state.ChartLabelHandles = chartLabelHandles;
  state.ColorGiven = colorGiven;
  state.Color = group.Color;
  state.Options = opts;
  group.UserData = state;
end
%=============================================================================
function ax = hostAxes(previous, ax)
  % the axes given, else the one of the last draw; empty when there is none
  if ~isempty(ax)
    return
  end
  if isstruct(previous) && isfield(previous, 'Axes') && isgraphics(previous.Axes)
    ax = previous.Axes;
  end
end
%=============================================================================
function given = colorWasGiven(group, previous, given)
  % a color given once stays given; a Color that changed since the last draw is given
  if ~isempty(given)
    return
  end
  given = isstruct(previous) && isfield(previous, 'ColorGiven') && previous.ColorGiven;
  if isstruct(previous) && isfield(previous, 'Color') && ~isequal(previous.Color, group.Color)
    given = true;
  end
end
%=============================================================================
function done = updateInPlace(group, ax, previous, opts)
  % A change of the line style, of the jitter, of the groups, of the legend, of
  % the labels or of the size and font alone updates the drawn rows and rulers, as
  % a full draw creates one line per row.
  done = false;
  changed = changedOptions(group, previous, opts);
  if isempty(changed) || ~all(ismember(changed, inPlaceOptionNames())) ...
      || ~all(isgraphics(previous.DataHandles))
    return
  end
  handles = previous.DataHandles;
  restyleRows(handles, ax, opts, changed);
  state = previous;
  normalized = previous.NormalizedData;
  placement = previous.Placement;
  rulersMoved = false;
  if any(strcmp(changed, 'Jitter'))
    [normalized, ~, placement] = chartRows(drawnColumns(group), opts);
    set(handles, {'YData'}, num2cell(normalized, 2));
    rulersMoved = true;
  end
  [state.ChartLabelHandles, labelsMoved] = updateChartLabels(group, ax, previous.ChartLabelHandles, ...
    opts, changed);
  rulersMoved = rulersMoved || labelsMoved;
  [state.Legend, opts] = refreshLegend(group, ax, handles, opts, changed, previous, ...
    size(normalized, 2), rulersMoved);
  if rulersMoved
    yLimits = chartYLimits(normalized);
    [state.AxisHandles, state.TickHandles] = redrawCoordinateAxes(group, ax, ...
      previous.AxisHandles, previous.TickHandles, previous.DataLimits, yLimits, opts, placement);
    applyParallelAxesState(ax, size(normalized, 2), yLimits, opts);
    state.NormalizedData = normalized;
    state.Placement = placement;
  end
  state.GroupData = opts.GroupData;
  state.Options = opts;
  group.UserData = state;
  done = true;
end
%=============================================================================
function [legendHandle, opts] = refreshLegend(group, ax, handles, opts, changed, previous, ...
    coordinateCount, rulersMoved)
  legendHandle = previous.Legend;
  if ~any(ismember(changed, {'LegendVisible', 'LegendTitle', 'GroupData', 'GroupVariable', ...
      'FontSize', 'FontName'}))
    return
  end
  [legendHandle, roomChanged] = updateParallelLegend(group, ax, handles, opts);
  if roomChanged
    % the room of the legend narrows the chart: its ticks follow the new width
    opts.AxesPixels = axesPixelSize(ax);
    if ~rulersMoved
      moveRulerMarks(previous.TickHandles, coordinateCount, opts.AxesPixels);
    end
  end
end
%=============================================================================
function changed = changedOptions(group, previous, opts)
  % the options that differ from the last draw, none when the data changed
  changed = {};
  if ~isstruct(previous) || ~isfield(previous, 'Options') || ~isfield(previous, 'Placement') ...
      || ~isequal(previous.Data, drawnColumns(group))
    return
  end
  names = fieldnames(opts);
  changed = names(~cellfun(@(name) isequal(previous.Options.(name), opts.(name)), names));
end
%=============================================================================
function names = inPlaceOptionNames()
  names = {'LineWidth', 'LineStyle', 'LineAlpha', 'MarkerStyle', 'MarkerSize', 'Jitter', ...
    'LegendVisible', 'LegendTitle', 'GroupData', 'GroupVariable', 'AxesPixels', 'FontSize', ...
    'FontName', 'Title', 'CoordinateLabel', 'DataLabel'};
end
%=============================================================================
function restyleRows(handles, ax, opts, changed)
  if any(ismember(changed, {'LineWidth', 'LineStyle', 'LineAlpha', 'MarkerStyle', 'MarkerSize'}))
    set(handles, 'LineWidth', opts.LineWidth, 'LineStyle', opts.LineStyle, ...
      'Marker', opts.MarkerStyle, 'MarkerSize', opts.MarkerSize);
  end
  if any(ismember(changed, {'LineAlpha', 'GroupData'}))
    colors = colorsForRows(ax, opts, numel(handles));
    alpha = repmat(opts.LineAlpha, numel(handles), 1);
    set(handles, {'Color'}, num2cell([colors, alpha], 2));
  end
end
%=============================================================================
function [labelHandles, moved] = updateChartLabels(group, ax, labelHandles, opts, changed)
  % new texts are written again and a new font or size restyles them; the plot box
  % they leave may move the rulers
  moved = false;
  if any(ismember(changed, {'Title', 'CoordinateLabel', 'DataLabel'}))
    deleteDataLabel(labelHandles, ax);
    labelHandles = drawChartLabels(group, ax, opts);
    moved = true;
  end
  if any(ismember(changed, {'AxesPixels', 'FontSize', 'FontName'}))
    % the ticks are those of a ruler of the new height, written in the new font
    updateLabelFonts(labelHandles, ax, opts);
    moved = true;
  end
end
%=============================================================================
function [axisHandles, tickHandles] = redrawCoordinateAxes(group, ax, oldAxis, oldTicks, ...
    limits, yLimits, opts, placement)
  % the drawn rulers take their new places when they keep the same ticks and labels;
  % otherwise they are drawn again
  prepareParallelAxes(ax, size(limits, 2), opts);
  specs = coordinateTickSpecs(group, ax, limits, yLimits, opts, placement);
  if moveRulers(oldAxis, oldTicks, specs, yLimits, opts)
    axisHandles = oldAxis;
    tickHandles = oldTicks;
    return
  end
  delete([oldAxis(isgraphics(oldAxis)), reshape(oldTicks(isgraphics(oldTicks)), 1, [])]);
  [axisHandles, tickHandles] = drawRulers(group, specs, yLimits, opts);
  placeRulersFirst(group, axisHandles, tickHandles);
end
%=============================================================================
function done = moveRulers(axisHandles, tickHandles, specs, yLimits, opts)
  done = false;
  n = numel(specs);
  if numel(axisHandles) ~= n || ~all(isgraphics(axisHandles)) || ~all(isgraphics(tickHandles))
    return
  end
  kinds = cellfun(@(spec) spec.Kinds, specs, 'UniformOutput', false);
  kinds = vertcat(kinds{:}, zeros(0, 1));
  if numel(kinds) ~= numel(tickHandles)
    return
  end
  if ~isempty(tickHandles)
    types = get(tickHandles, {'Type'});
    if ~isequal(strcmp(types(:), 'text'), kinds == 2)
      return
    end
  end
  set(axisHandles, 'YData', yLimits);
  lineX = cellfun(@(spec) spec.LineX, specs, 'UniformOutput', false);
  lineY = cellfun(@(spec) spec.LineY, specs, 'UniformOutput', false);
  lines = tickHandles(kinds == 1);
  if ~isempty(lines)
    set(lines, {'XData'}, num2cell(vertcat(lineX{:}), 2), {'YData'}, num2cell(vertcat(lineY{:}), 2));
  end
  texts = tickHandles(kinds == 2);
  if ~isempty(texts)
    positions = cellfun(@(spec) spec.TextPosition, specs, 'UniformOutput', false);
    strings = cellfun(@(spec) spec.TextString, specs, 'UniformOutput', false);
    alignments = cellfun(@(spec) spec.TextAlignment, specs, 'UniformOutput', false);
    set(texts, {'Position'}, num2cell(vertcat(positions{:}), 2), {'String'}, vertcat(strings{:}), ...
      {'HorizontalAlignment'}, vertcat(alignments{:}));
    set(texts, 'FontSize', opts.FontSize, 'FontName', opts.FontName);
  end
  done = true;
end
%=============================================================================
function placeRulersFirst(group, axisHandles, tickHandles)
  % the rulers come before the rows among the children, both in the order drawn
  rulers = [axisHandles(:); tickHandles(:)];
  children = group.Children;
  m = numel(rulers);
  if m > 0 && m <= numel(children) && any(children(end) == rulers) ...
      && any(children(end - m + 1) == rulers)
    % drawn last, the rulers end the children in the order they were drawn
    group.Children = [children(end - m + 1:end); children(1:end - m)];
    return
  end
  isRuler = arrayfun(@(child) any(child == rulers), children);
  group.Children = [children(isRuler); children(~isRuler)];
end
%=============================================================================
function syncGroupData(group, previous)
  % a group variable gives the groups from the source table; set to empty, the
  % rows are no longer grouped
  source = group.SourceTable;
  if isempty(source) || ~(istable(source) || istimetable(source))
    return
  end
  variable = group.GroupVariable;
  if isempty(variable)
    if groupedBefore(previous) && ~isempty(group.GroupData)
      group.GroupData = [];
    end
    return
  end
  groupData = graphicsTableVariable(source, variable);
  groupData = groupData(:);
  if ~isequal(groupData, group.GroupData)
    group.GroupData = groupData;
  end
end
%=============================================================================
function tf = groupedBefore(previous)
  % the last draw took its groups from a group variable
  tf = isstruct(previous) && isfield(previous, 'Options') ...
    && ~isempty(previous.Options.GroupVariable);
end
%=============================================================================
function name = groupVariableName(group)
  % the name of the group variable, also when it is given by its index
  name = '';
  variable = group.GroupVariable;
  if isempty(variable)
    return
  end
  if isnumeric(variable) || islogical(variable)
    source = group.SourceTable;
    if istable(source) || istimetable(source)
      [~, name] = graphicsTableVariable(source, variable);
    end
  else
    name = char(variable);
  end
end
%=============================================================================
function pixels = axesPixelSize(ax)
  % width and height in pixels of the axes holding the chart; [0 0] when unknown
  pixels = [0 0];
  fig = ancestor(ax, 'figure');
  if ~isempty(fig) && strcmp(ax.Units, 'normalized')
    pixels = max(ax.Position(3:4) .* fig.Position(3:4), 0);
  end
end
%=============================================================================
function data = drawnColumns(group)
  % the columns of the data drawn as coordinates, in the order CoordinateData gives
  data = group.Data;
  columns = group.CoordinateData;
  if ~isempty(columns) && isnumeric(columns) && all(columns >= 1 & columns <= size(data, 2))
    data = data(:, columns);
  end
end
%=============================================================================
function categoryNames = coordinateCategories(group, n, columns)
  % the categories of each coordinate read from the source table, {} for a numeric one
  if isempty(columns)
    columns = 1:n;
  end
  categoryNames = repmat({{}}, 1, numel(columns));
  source = group.SourceTable;
  if isempty(source) || ~(istable(source) || istimetable(source))
    return
  end
  variables = group.CoordinateVariables;
  if isempty(variables)
    variables = {};
  end
  try
    [codes, ~, names] = parallelplotTableColumns(source, cellstr(variables));
  catch
    return
  end
  if isequaln(codes, group.Data) && all(columns >= 1 & columns <= n)
    categoryNames = names(columns);
  end
end
%=============================================================================
function [normalized, limits, placement] = chartRows(data, opts)
  % the rows as drawn: normalized, categories placed, jittered
  [normalized, limits] = normalizeParallelData(data, opts.DataNormalization);
  [normalized, placement] = placeCategories(normalized, data, opts.Categories);
  normalized = jitterRows(normalized, opts.Jitter);
end
%=============================================================================
function [normalized, placement] = placeCategories(normalized, data, categoryNames)
  % The categories of a coordinate are spread evenly from the lowest to the
  % highest of 0, 1 and the numeric coordinates; a single category stands half way.
  isCategory = ~cellfun(@isempty, categoryNames);
  placement = [0 1];
  if ~any(isCategory)
    return
  end
  numeric = normalized(:, ~isCategory);
  numeric = numeric(isfinite(numeric));
  placement = [min([0; numeric(:)]), max([1; numeric(:)])];
  for k = find(isCategory)
    normalized(:, k) = categoryPlaces(data(:, k), numel(categoryNames{k}), placement);
  end
end
%=============================================================================
function places = categoryPlaces(codes, count, placement)
  % where the categories 1..count stand
  if count == 1
    places = mean(placement) + 0 * codes;
    return
  end
  places = placement(1) + (codes - 1) * (placement(2) - placement(1)) / (count - 1);
end
%=============================================================================
function yLimits = chartYLimits(normalized)
  % the lines with a twentieth of their extent above and below
  values = normalized(isfinite(normalized));
  if isempty(values)
    yLimits = [-0.05, 1.05];
    return
  end
  low = min(values);
  high = max(values);
  extent = high - low;
  if extent == 0
    extent = 1;
  end
  yLimits = [low - 0.05 * extent, high + 0.05 * extent];
end
%=============================================================================
function opts = chartOptions(group, colorGiven)
  opts = struct();
  opts.CoordinateTickLabels = group.CoordinateTickLabels;
  opts.GroupData = group.GroupData;
  opts.GroupVariable = groupVariableName(group);
  opts.DataNormalization = char(group.DataNormalization);
  opts.LineWidth = group.LineWidth;
  opts.LineStyle = char(group.LineStyle);
  opts.LineAlpha = group.LineAlpha;
  opts.Jitter = group.Jitter;
  opts.MarkerStyle = char(group.MarkerStyle);
  opts.MarkerSize = group.MarkerSize;
  opts.LegendTitle = char(group.LegendTitle);
  opts.CoordinateLabel = char(group.CoordinateLabel);
  opts.DataLabel = char(group.DataLabel);
  opts.LegendVisible = char(group.LegendVisible);
  opts.Title = char(group.Title);
  opts.FontName = char(group.FontName);
  opts.FontSize = group.FontSize;
  opts.Color = group.Color;
  opts.ColorGiven = colorGiven;
  opts.RulerColor = [33 33 33] / 255;
end
%=============================================================================
function handles = drawChartLabels(parent, ax, opts)
  % the coordinate label and the title are those of the axes; the data label
  % stands left of the first coordinate
  handles = gobjects(0, 1);
  ax.XLabel.String = opts.CoordinateLabel;
  ax.Title.String = opts.Title;
  if ~isempty(opts.CoordinateLabel)
    handles(end + 1, 1) = ax.XLabel;
  end
  if ~isempty(opts.DataLabel)
    handles(end + 1, 1) = nelson.graphics.internal.text('Parent', parent, 'Position', [0.36, 0.5, 0], ...
      'String', opts.DataLabel, 'Rotation', 90, 'HorizontalAlignment', 'center', ...
      'VerticalAlignment', 'bottom', 'FontSize', opts.FontSize * 1.1, 'FontName', opts.FontName, ...
      'Clipping', 'off');
  end
  if ~isempty(opts.Title)
    handles(end + 1, 1) = ax.Title;
  end
end
%=============================================================================
function [normalized, limits] = normalizeParallelData(data, method)
  limits = [min(data, [], 1); max(data, [], 1)];
  normalized = data;
  if strcmp(method, 'none')
    return
  end
  span = limits(2, :) - limits(1, :);
  % a constant coordinate stands half way up
  origin = limits(1, :);
  origin(span == 0) = origin(span == 0) - 0.5;
  span(span == 0) = 1;
  normalized = (data - repmat(origin, size(data, 1), 1)) ./ repmat(span, size(data, 1), 1);
end
%=============================================================================
function normalized = jitterRows(normalized, amount)
  % A row moves by the same draw on every coordinate, as a fraction of the extent
  % of the coordinate shared between its distinct values; around a constant
  % coordinate the rows stay centred. The draws come from a stream of their own:
  % the chart is the same each time and the random state is left alone.
  if amount == 0 || isempty(normalized)
    return
  end
  stream = RandStream('dsfmt19937', 'Seed', 0);
  draws = amount * (rand(stream, size(normalized, 1), 1) - 0.5);
  for k = 1:size(normalized, 2)
    column = normalized(:, k);
    finite = isfinite(column);
    values = unique(column(finite));
    if isempty(values)
      continue
    end
    extent = values(end) - values(1);
    if extent > 0
      normalized(:, k) = column + draws * (extent / numel(values));
    else
      normalized(:, k) = column + draws - mean(draws(finite));
    end
  end
end
%=============================================================================
function [axisHandles, tickHandles] = drawCoordinateAxes(parent, ax, limits, yLimits, opts, placement)
  specs = coordinateTickSpecs(parent, ax, limits, yLimits, opts, placement);
  [axisHandles, tickHandles] = drawRulers(parent, specs, yLimits, opts);
end
%=============================================================================
function specs = coordinateTickSpecs(parent, ax, limits, yLimits, opts, placement)
  % the ticks are those of a ruler as tall as the box laid without the coordinate
  % label and the title, in the font that follows the figure size
  n = size(limits, 2);
  specs = cell(1, n);
  tickAxes = rulerAxes(ax, parent.CoordinateRulerLength, opts);
  for k = 1:n
    if isempty(opts.Categories{k})
      ticks = coordinateTicks(tickAxes, limits(:, k));
      [places, texts] = numericTickPlaces(ticks, limits(:, k), opts);
    else
      % a categorical coordinate names its categories
      texts = opts.Categories{k};
      places = categoryPlaces((1:numel(texts))', numel(texts), placement);
    end
    specs{k} = coordinateTickSpec(k, n, places, texts, yLimits, opts);
  end
  if ~isequal(tickAxes, ax)
    delete(tickAxes);
  end
end
%=============================================================================
function [axisHandles, tickHandles] = drawRulers(parent, specs, yLimits, opts)
  % one ruler per coordinate over the whole height of the axes, then its ticks and labels
  n = numel(specs);
  axisHandles = gobjects(1, n);
  tickHandles = gobjects(0, 1);
  for k = 1:n
    axisHandles(k) = nelson.graphics.internal.line('Parent', parent, 'XData', [k k], 'YData', yLimits, ...
      'Color', opts.RulerColor, 'LineWidth', 1, 'Clipping', 'off');
    tickHandles = [tickHandles; drawCoordinateTicks(parent, specs{k}, opts)];
  end
end
%=============================================================================
function tickAxes = rulerAxes(ax, ruler, opts)
  % a hidden axes of the ruler height and font, the chart keeping its axes where it
  % laid it
  tickAxes = ax;
  fig = ancestor(ax, 'figure');
  if numel(ruler) < 2 || ~(ruler(1) > 0) || isempty(fig)
    return
  end
  current = fig.CurrentAxes;
  tickAxes = axes(fig, 'Units', 'pixels', 'Position', [1 1 100 ruler(1)], ...
    'Visible', 'off', 'HandleVisibility', 'off', 'FontSize', ruler(2), ...
    'FontName', opts.FontName);
  fig.CurrentAxes = current;
end
%=============================================================================
function [places, texts] = numericTickPlaces(ticks, limits, opts)
  % heights of the ticks of a numeric coordinate and their labels
  span = limits(2) - limits(1);
  if span == 0 || strcmp(opts.DataNormalization, 'none')
    span = 1;
  end
  low = limits(1);
  if strcmp(opts.DataNormalization, 'none')
    low = 0;
  elseif limits(2) == limits(1)
    % a constant coordinate stands half way up
    low = limits(1) - 0.5;
  end
  places = (ticks(:) - low) / span;
  texts = arrayfun(@tickLabel, ticks(:)', 'UniformOutput', false);
end
%=============================================================================
function spec = coordinateTickSpec(coordinateIndex, coordinateCount, places, texts, yLimits, opts)
  % ticks point into the chart: to the right of the coordinates of the left half
  % and to the left of the others, whose labels stand on their right; a label
  % that would cross the top or bottom of the axes is left out
  axesPixels = opts.AxesPixels;
  pixelsPerX = 1;
  pixelsPerY = 1;
  if all(axesPixels > 0)
    pixelsPerX = axesPixels(1) / coordinateCount;
    pixelsPerY = axesPixels(2) / (yLimits(2) - yLimits(1));
  end
  tickLength = 0.01 * max(axesPixels) / pixelsPerX;
  % half a line of text: ascent and descent of the font, 1.117 of its size
  halfLabel = 0.5 * 1.117 * opts.FontSize * 96 / 72 / pixelsPerY;
  direction = 1;
  labelSide = -1;
  labelGap = 4.1 / pixelsPerX;
  labelAlignment = 'right';
  if coordinateIndex > ceil(coordinateCount / 2)
    direction = -1;
    labelSide = 1;
    labelGap = 5.7 / pixelsPerX;
    labelAlignment = 'left';
  end
  spec = struct('Kinds', zeros(0, 1), 'LineX', zeros(0, 2), 'LineY', zeros(0, 2), ...
    'TextPosition', zeros(0, 3), 'TextString', {cell(0, 1)}, 'TextAlignment', {cell(0, 1)});
  for k = 1:numel(places)
    y = places(k);
    if y < yLimits(1) - 1e-9 || y > yLimits(2) + 1e-9
      continue
    end
    spec.Kinds(end + 1, 1) = 1;
    spec.LineX(end + 1, :) = coordinateIndex + [0, direction * tickLength];
    spec.LineY(end + 1, :) = [y y];
    if y - halfLabel < yLimits(1) || y + halfLabel > yLimits(2)
      continue
    end
    spec.Kinds(end + 1, 1) = 2;
    spec.TextPosition(end + 1, :) = [coordinateIndex + labelSide * labelGap, y, 0];
    spec.TextString{end + 1, 1} = texts{k};
    spec.TextAlignment{end + 1, 1} = labelAlignment;
  end
end
%=============================================================================
function handles = drawCoordinateTicks(parent, spec, opts)
  % the ticks and labels of one coordinate, in the order of the spec
  handles = gobjects(numel(spec.Kinds), 1);
  lineIndex = 0;
  textIndex = 0;
  for k = 1:numel(spec.Kinds)
    if spec.Kinds(k) == 1
      lineIndex = lineIndex + 1;
      handles(k) = nelson.graphics.internal.line('Parent', parent, 'XData', spec.LineX(lineIndex, :), ...
        'YData', spec.LineY(lineIndex, :), 'Color', opts.RulerColor, 'LineWidth', 0.5, ...
        'Clipping', 'off');
    else
      textIndex = textIndex + 1;
      handles(k) = nelson.graphics.internal.text('Parent', parent, 'Position', spec.TextPosition(textIndex, :), ...
        'String', spec.TextString{textIndex}, ...
        'HorizontalAlignment', spec.TextAlignment{textIndex}, 'VerticalAlignment', 'middle', ...
        'Color', opts.RulerColor, 'FontSize', opts.FontSize, 'FontName', opts.FontName, ...
        'Clipping', 'off');
    end
  end
end
%=============================================================================
function deleteDataLabel(labelHandles, ax)
  % the data label is a text of the chart; the other labels belong to the axes
  for k = 1:numel(labelHandles)
    label = labelHandles(k);
    if isgraphics(label) && ~isequal(label, ax.XLabel) && ~isequal(label, ax.Title)
      delete(label);
    end
  end
end
%=============================================================================
function updateLabelFonts(labelHandles, ax, opts)
  % the coordinate label and the title follow the font of the axes, the data
  % label is written 1.1 times larger
  ax.FontSize = opts.FontSize;
  ax.FontName = opts.FontName;
  for k = 1:numel(labelHandles)
    label = labelHandles(k);
    if isgraphics(label) && ~isequal(label, ax.XLabel) && ~isequal(label, ax.Title)
      set(label, 'FontSize', opts.FontSize * 1.1, 'FontName', opts.FontName);
    end
  end
end
%=============================================================================
function moveRulerMarks(tickHandles, coordinateCount, axesPixels)
  % A new width of the chart changes the length of the ticks and the gap of their
  % labels, in data units; their heights stay.
  if isempty(tickHandles) || ~all(axesPixels > 0) || ~all(isgraphics(tickHandles))
    return
  end
  pixelsPerX = axesPixels(1) / coordinateCount;
  tickLength = 0.01 * max(axesPixels) / pixelsPerX;
  types = get(tickHandles, {'Type'});
  isText = strcmp(types(:), 'text');
  lines = tickHandles(~isText);
  if ~isempty(lines)
    x = get(lines, {'XData'});
    x = vertcat(x{:});
    direction = sign(x(:, 2) - x(:, 1));
    x(:, 2) = x(:, 1) + direction * tickLength;
    set(lines, {'XData'}, num2cell(x, 2));
  end
  texts = tickHandles(isText);
  if ~isempty(texts)
    positions = get(texts, {'Position'});
    positions = vertcat(positions{:});
    coordinates = round(positions(:, 1));
    gaps = repmat(4.1 / pixelsPerX, numel(texts), 1);
    gaps(coordinates > ceil(coordinateCount / 2)) = 5.7 / pixelsPerX;
    positions(:, 1) = coordinates + sign(positions(:, 1) - coordinates) .* gaps;
    set(texts, {'Position'}, num2cell(positions, 2));
  end
end
%=============================================================================
function ticks = coordinateTicks(ax, limits)
  % The automatic ticks of a y ruler of the axes height spanning the limits of
  % the coordinate, one step more on each side.
  low = limits(1);
  high = limits(2);
  if ~isfinite(low) || ~isfinite(high) || high <= low
    ticks = low;
    return
  end
  ax.YLim = [low, high];
  ticks = ax.YTick;
  if numel(ticks) < 2
    return
  end
  step = ticks(2) - ticks(1);
  ticks = (ceil(low / step - 1e-9) - 1:floor(high / step + 1e-9) + 1) * step;
end
%=============================================================================
function label = tickLabel(value)
  if abs(value - round(value)) < 1e-12
    label = sprintf('%d', round(value));
  else
    label = sprintf('%g', value);
  end
end
%=============================================================================
function dataHandles = drawParallelRows(parent, ax, normalized, opts)
  n = size(normalized, 1);
  handles = cell(n, 1);
  colors = colorsForRows(ax, opts, n);
  x = 1:size(normalized, 2);
  for k = 1:n
    % the color is given: the line takes nothing from the color order
    handles{k} = nelson.graphics.internal.line('Parent', parent, 'XData', x, 'YData', normalized(k, :), ...
      'Color', [colors(k, :), opts.LineAlpha], 'LineWidth', opts.LineWidth, ...
      'LineStyle', opts.LineStyle, 'Marker', opts.MarkerStyle, 'MarkerSize', opts.MarkerSize);
  end
  dataHandles = vertcat(gobjects(0, 1), handles{:});
end
%=============================================================================
function colors = colorsForRows(ax, opts, n)
  % one group, or a color given to the chart: every row takes the chart color
  if opts.ColorGiven || isempty(opts.GroupData)
    colors = repmat(validatecolor(opts.Color), n, 1);
    return
  end
  order = ax.ColorOrder;
  colors = zeros(n, 3);
  groupIndex = groupIndices(opts.GroupData, n);
  for k = 1:n
    colors(k, :) = order(1 + mod(groupIndex(k) - 1, size(order, 1)), :);
  end
end
%=============================================================================
function [lg, roomChanged] = updateParallelLegend(group, ax, dataHandles, opts)
  % the legend of the groups stands at the top right, beside the chart, which
  % leaves it its width
  lg = ax.Legend;
  room = 0;
  if isempty(opts.GroupData) || strcmp(opts.LegendVisible, 'off')
    if ~isempty(lg) && isgraphics(lg)
      lg.Visible = 'off';
    end
  else
    [~, first, labels] = groupsInOrder(opts.GroupData);
    lg = legend(ax, dataHandles(first), labels, 'Location', 'northeastoutside', ...
      'Interpreter', 'none', 'FontSize', 0.9 * opts.FontSize, 'FontName', opts.FontName);
    titleText = opts.LegendTitle;
    if isempty(titleText)
      titleText = opts.GroupVariable;
    end
    lg.Title.String = titleText;
    lg.PickableParts = 'none';
    lg.Visible = 'on';
    fig = ancestor(ax, 'figure');
    room = lg.Position(3) * fig.Position(3);
  end
  roomChanged = abs(group.LegendRoom - room) > 1e-9;
  if roomChanged
    group.LegendRoom = room;
  end
end
%=============================================================================
function [index, first, labels] = groupsInOrder(groupData)
  % the group of each row, numbered in the order the groups first come, the
  % first row of each group and the names of the groups
  if iscategorical(groupData) || isstring(groupData)
    keys = cellstr(groupData(:));
  elseif ischar(groupData)
    keys = cellstr(groupData(:));
  elseif iscellstr(groupData)
    keys = groupData(:);
  elseif isnumeric(groupData) || islogical(groupData)
    keys = double(groupData(:));
  else
    [index, first, labels] = groupsByComparison(groupData);
    return
  end
  [~, first, index] = unique(keys, 'stable');
  if iscell(keys)
    labels = reshape(keys(first), 1, []);
  else
    labels = arrayfun(@num2str, reshape(keys(first), 1, []), 'UniformOutput', false);
  end
end
%=============================================================================
function [index, first, labels] = groupsByComparison(groupData)
  % values of any other kind are compared one by one
  n = numel(groupData);
  index = zeros(n, 1);
  first = zeros(0, 1);
  labels = {};
  for k = 1:n
    value = groupData(k);
    found = 0;
    for j = 1:numel(first)
      if isequal(value, groupData(first(j)))
        found = j;
        break
      end
    end
    if found == 0
      first(end + 1, 1) = k;
      labels{end + 1} = groupLabel(value);
      found = numel(first);
    end
    index(k) = found;
  end
end
%=============================================================================
function label = groupLabel(value)
  if iscell(value)
    label = value{1};
  elseif isnumeric(value) || islogical(value)
    label = num2str(value);
  else
    label = char(string(value));
  end
end
%=============================================================================
function index = groupIndices(groupData, n)
  index = ones(n, 1);
  if isempty(groupData)
    return
  end
  if numel(groupData) ~= n
    error('Nelson:parallelplot:invalidGroupData', 'GroupData must have one element per row.');
  end
  index = groupsInOrder(groupData);
end
%=============================================================================
function prepareParallelAxes(ax, n, opts)
  % font and modes the coordinate ticks are computed with
  ax.FontSize = opts.FontSize;
  ax.FontName = opts.FontName;
  ax.XLim = [0.5, n + 0.5];
  ax.YTickMode = 'auto';
end
%=============================================================================
function applyParallelAxesState(ax, n, yLimits, opts)
  % a white box whose x ruler names the coordinates; its y ruler stays hidden
  ax.YLim = yLimits;
  ax.XTick = 1:n;
  ax.XTickLabel = opts.CoordinateTickLabels;
  ax.YTick = [];
  ax.Color = [1 1 1];
  ax.XColor = opts.RulerColor;
  ax.YColor = opts.RulerColor;
  ax.TickDir = 'in';
  ax.TickLength = [0.01 0.025];
  ax.Box = 'off';
  ax.Visible = 'on';
  ax.YAxis.Visible = 'off';
end
%=============================================================================
