%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Rebuilds a heatmap chart in place after one of its properties is dot-set.
% The C++ set builtin calls this with the heatmap group; it pulls the live
% property values over the stored options and redraws the internal primitives.
function heatmapRefresh(h)
  if numel(h) ~= 1 || ~isgraphics(h)
    return
  end
  state = get(h, 'UserData');
  if ~isstruct(state) || ~isfield(state, 'Options') || ~isfield(state, 'ColorData')
    return
  end
  opts = state.Options;
  liveProps = {'ColorLimits', 'ColorbarVisible', 'GridVisible', 'CellLabelFormat', ...
    'CellLabelColor', 'MissingDataLabel', 'ColorMethod', 'FontColor', 'FontSize', ...
    'Colormap', 'Title', 'XLabel', 'YLabel', 'Visible', 'MissingDataColor'};
  for k = 1:numel(liveProps)
    name = liveProps{k};
    try
      opts.(name) = get(h, name);
    catch
    end
  end
  % Parent reports the container: the host axes is kept in the chart state
  if ~isfield(state, 'Axes') || ~isgraphics(state.Axes, 'axes')
    return
  end
  ax = state.Axes;
  % the displayed matrix follows XDisplayData / YDisplayData
  displayed = get(h, 'ColorDisplayData');
  if isempty(displayed)
    displayed = state.ColorData;
  end
  xLabels = displayedLabels(h, 'X', state.XData, size(displayed, 2));
  yLabels = displayedLabels(h, 'Y', state.YData, size(displayed, 1));
  scaled = scaleColors(displayed, get(h, 'ColorScaling'));
  if strcmp(get(h, 'ColorLimitsMode'), 'auto')
    limits = automaticLimits(scaled);
    opts.ColorLimits = limits;
    if ~isequal(get(h, 'ColorLimits'), limits)
      % giving the limits switches the mode to manual: put it back afterwards
      set(h, 'ColorLimits', limits);
      set(h, 'ColorLimitsMode', 'auto');
    end
  end
  opts.LabelValues = displayed;
  xCategories = displayedLabels(h, 'XNone', state.XData, size(displayed, 2));
  yCategories = displayedLabels(h, 'YNone', state.YData, size(displayed, 1));
  opts.XRange = limitRange(get(h, 'XLimits'), xCategories, numel(xLabels));
  opts.YRange = limitRange(get(h, 'YLimits'), yCategories, numel(yLabels));
  heatmapDrawContents(ax, h, scaled, xLabels, yLabels, opts);
  % the chart keeps its source data; the drawing above shows the scaled view
  state = get(h, 'UserData');
  state.ColorData = displayedSource(h, state);
  set(h, 'UserData', state);
end
%=============================================================================
function data = displayedSource(h, state)
  data = get(h, 'ColorData');
  if isempty(data)
    data = state.ColorData;
  end
end
%=============================================================================
% Tick labels of the displayed categories: the display labels when they match,
% else the displayed data, else the stored labels.
% With axisName 'XNone' / 'YNone', the categories themselves (display data).
function labels = displayedLabels(h, axisName, fallback, count)
  labels = {};
  if numel(axisName) == 1
    labels = toCellText(get(h, [axisName, 'DisplayLabels']));
  end
  if numel(labels) ~= count
    labels = toCellText(get(h, [axisName(1), 'DisplayData']));
  end
  if numel(labels) ~= count
    labels = toCellText(fallback);
  end
end
%=============================================================================
function labels = toCellText(value)
  if isempty(value)
    labels = {};
  elseif iscell(value)
    labels = cell(1, numel(value));
    for k = 1:numel(value)
      item = value{k};
      if isnumeric(item)
        item = num2str(item);
      end
      labels{k} = char(item);
    end
  elseif isstring(value)
    labels = cellstr(value(:)');
  elseif isnumeric(value)
    labels = arrayfun(@num2str, value(:)', 'UniformOutput', false);
  else
    labels = cellstr(value);
  end
  labels = labels(:)';
end
%=============================================================================
% scaledcolumns / scaledrows map each column / row onto [0 1]; log maps the
% values through log (non-positive values become missing).
function scaled = scaleColors(data, scaling)
  data = double(data);
  switch scaling
    case 'scaledcolumns'
      scaled = normalizeColumns(data);
    case 'scaledrows'
      scaled = normalizeColumns(data')';
    case 'log'
      scaled = data;
      scaled(scaled <= 0) = NaN;
      scaled = log(scaled);
    otherwise
      scaled = data;
  end
end
%=============================================================================
function scaled = normalizeColumns(data)
  scaled = data;
  for j = 1:size(data, 2)
    column = data(:, j);
    finiteValues = column(isfinite(column));
    if isempty(finiteValues)
      continue
    end
    low = min(finiteValues);
    high = max(finiteValues);
    if high > low
      scaled(:, j) = (column - low) / (high - low);
    else
      scaled(:, j) = zeros(size(column));
      scaled(isnan(column), j) = NaN;
    end
  end
end
%=============================================================================
function limits = automaticLimits(data)
  finiteValues = data(isfinite(data));
  if isempty(finiteValues)
    limits = [0 1];
    return
  end
  limits = [min(finiteValues(:)), max(finiteValues(:))];
  if limits(1) == limits(2)
    limits(2) = limits(1) + 1;
  end
end
%=============================================================================
% Indices of the first and last displayed category inside the limits.
function range = limitRange(limits, labels, count)
  range = [1, count];
  if ~iscell(limits) || numel(limits) ~= 2 || count == 0
    return
  end
  first = find(strcmp(labels, char(limits{1})), 1);
  last = find(strcmp(labels, char(limits{2})), 1);
  if ~isempty(first) && ~isempty(last) && first <= last
    range = [first, last];
  end
end
%=============================================================================
