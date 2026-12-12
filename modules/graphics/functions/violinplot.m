%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = violinplot(varargin)
  narginchk(1, 1000);
  nargoutchk(0, 1);
  args = convertStringToCharArgs(varargin);
  [parent, args] = graphicsParseParent(args);
  [posArgs, optionArgs] = splitDataAndOptions(args);
  series = parseViolinData(posArgs, optionArgs);
  ax = graphicsTargetAxes(parent);
  handles = [];
  drawOptions = drawingOptions(optionArgs);
  [series, categoryLabels] = categoricalPositions(ax, series, drawOptions);
  for k = 1:numel(series)
    % the data are stored as rows
    violinArgs = [{'Parent', ax, 'XData', reshape(series(k).XData, 1, []), ...
      'YData', reshape(series(k).YData, 1, [])}, ...
      optionArgs, series(k).Modes];
    h = nelson.graphics.internal.violinplot(violinArgs{:});
    handles = [handles, h];
  end
  applyViolinAxes(ax, series, drawOptions, categoryLabels);
  keepNumericPositions(ax, handles, series, drawOptions);
  if nargout == 1
    varargout{1} = handles;
  end
end
%=============================================================================
function [posArgs, optionArgs] = splitDataAndOptions(args)
  firstOption = numel(args) + 1;
  for k = 1:numel(args)
    if isViolinOptionName(args{k}) || (k > 1 && (ischar(args{k}) || isStringScalar(args{k})))
      firstOption = k;
      break
    end
  end
  posArgs = args(1:firstOption - 1);
  optionArgs = normalizeOptions(args(firstOption:end));
  names = optionArgs(1:2:end);
  hasPoints = any(strcmp(names, 'EvaluationPoints'));
  hasDensities = any(strcmp(names, 'DensityValues'));
  if isempty(posArgs)
    if ~(hasPoints && hasDensities)
      error('Nelson:notEnoughInputs', 'Not enough input arguments.');
    end
  elseif hasPoints || hasDensities
    error('Nelson:violinplot:densityWithSampleData', ...
      '''EvaluationPoints'' and ''DensityValues'' are not supported if sample data is specified.');
  end
end
%=============================================================================
function args = normalizeOptions(args)
  if rem(numel(args), 2) ~= 0
    error('Nelson:graphics:nameValueArgumentsExpected', 'Name-value arguments expected.');
  end
  for k = 1:2:numel(args)
    name = canonicalOptionName(args{k});
    args{k} = name;
  end
end
%=============================================================================
function series = parseViolinData(posArgs, optionArgs)
  if isempty(posArgs)
    series = densitySeries(optionArgs);
  elseif numel(posArgs) == 1
    series = dataOnlySeries(posArgs{1});
  elseif numel(posArgs) == 2
    series = groupedSeries(posArgs{1}, posArgs{2});
  else
    error('Nelson:graphics:tooManyDataArguments', 'Too many data arguments.');
  end
end
%=============================================================================
function series = densitySeries(optionArgs)
  % Precomputed densities: one violin per column of EvaluationPoints.
  points = optionArgs{find(strcmp(optionArgs(1:2:end), 'EvaluationPoints'), 1) * 2};
  if isvector(points)
    count = 1;
  else
    count = size(points, 2);
  end
  series = struct('XData', zeros(1, 0), 'YData', zeros(1, 0), 'Labels', {{}}, ...
    'Positions', 1:count, 'Modes', {{'XDataMode', 'auto', 'YDataMode', 'auto'}}, ...
    'Categories', []);
end
%=============================================================================
function series = dataOnlySeries(y)
  if ~isnumeric(y)
    error('Nelson:validators:mustBeNumeric', '%s must be numeric.', 'Value');
  end
  % the columns are the categories '1', '2', ... of a categorical ruler; positions
  % taken from the column order leave XDataMode 'auto'
  if isvector(y)
    y = y(:);
  end
  count = size(y, 2);
  names = arrayfun(@(k) sprintf('%d', k), 1:count, 'UniformOutput', false);
  series = repmat(struct('XData', [], 'YData', [], 'Labels', {{}}, 'Positions', [], ...
    'Modes', {{'XDataMode', 'auto'}}, 'Categories', []), 1, count);
  for k = 1:count
    values = y(:, k);
    series(k).Positions = k;
    series(k).XData = k * ones(size(values));
    series(k).YData = values;
    series(k).Categories = categorical(repmat(names(k), size(values)), names);
  end
end
%=============================================================================
function series = groupedSeries(xgroup, y)
  if ~isnumeric(y)
    error('Nelson:validators:mustBeNumeric', '%s must be numeric.', 'Value');
  end
  values = y(:);
  [x, labels] = groupPositions(xgroup, numel(values));
  groups = [];
  if ~isnumeric(xgroup)
    % text or categorical groups are the categories of a categorical ruler
    groups = xgroup(:);
    if ~iscategorical(groups)
      groups = categorical(cellstr(groups));
    end
    labels = {};
  end
  series = struct('XData', x(:), 'YData', values, 'Labels', {labels}, ...
    'Positions', x(:), 'Modes', {{}}, 'Categories', groups);
end
%=============================================================================
function [x, labels] = groupPositions(xgroup, n)
  labels = {};
  if isnumeric(xgroup)
    if isscalar(xgroup)
      x = repmat(double(xgroup), n, 1);
    else
      x = double(xgroup(:));
    end
  else
    raw = xgroup(:);
    [labels, dummy, x] = unique(raw, 'stable');
    dummy;
  end
  if numel(x) ~= n
    error('Nelson:graphics:invalidGroupData', 'Group data must have the same number of elements as data.');
  end
end
%=============================================================================
function [series, labels] = categoricalPositions(ax, series, opts)
  % Categorical positions become their codes on the categorical ruler, after the
  % categories the held axes already shows.
  labels = {};
  dimension = 'x';
  if strcmp(opts.Orientation, 'horizontal')
    dimension = 'y';
  end
  for k = 1:numel(series)
    if isempty(series(k).Categories)
      continue
    end
    [codes, labels] = categoricalAxisCodes(ax, series(k).Categories, dimension);
    series(k).XData = codes(:);
    series(k).Positions = unique(codes(isfinite(codes)));
  end
end
%=============================================================================
function applyViolinAxes(ax, series, opts, categoryLabels)
  if ~isempty(categoryLabels)
    if strcmp(opts.Orientation, 'horizontal')
      nelson.graphics.internal.axisCategorical(ax, 'y', categoryLabels);
    else
      nelson.graphics.internal.axisCategorical(ax, 'x', categoryLabels);
    end
    finishViolinAxes(ax);
    return
  end
  labels = {};
  positions = [];
  for k = 1:numel(series)
    positions = [positions; series(k).Positions(:)];
    if ~isempty(series(k).Labels)
      labels = series(k).Labels;
    end
  end
  positions = unique(positions(isfinite(positions)));
  % numeric violins held on a categorical ruler keep its limits
  if strcmp(opts.Orientation, 'horizontal')
    categoricalRuler = iscategorical(ax.YLim);
  else
    categoricalRuler = iscategorical(ax.XLim);
  end
  if categoricalRuler
    finishViolinAxes(ax);
    return
  end
  if ~isempty(positions)
    if strcmp(opts.Orientation, 'horizontal')
      ax.YLim = [min(positions) - 0.5, max(positions) + 0.5];
    else
      ax.XLim = [min(positions) - 0.5, max(positions) + 0.5];
    end
  end
  if ~isempty(labels)
    if strcmp(opts.Orientation, 'horizontal')
      ax.YTick = 1:numel(labels);
      ax.YTickLabel = labels(:);
    else
      ax.XTick = 1:numel(labels);
      ax.XTickLabel = labels(:);
    end
  end
  finishViolinAxes(ax);
end
%=============================================================================
function keepNumericPositions(ax, handles, series, opts)
  % Numeric violins held on a categorical ruler read their positions back as numbers:
  % setting them again records them as given.
  if strcmp(opts.Orientation, 'horizontal')
    categoricalRuler = iscategorical(ax.YLim);
  else
    categoricalRuler = iscategorical(ax.XLim);
  end
  if ~categoricalRuler
    return
  end
  for k = 1:numel(series)
    if isempty(series(k).Categories) && ~isempty(series(k).XData)
      set(handles(k), 'XData', reshape(series(k).XData, 1, []));
    end
  end
end
%=============================================================================
function finishViolinAxes(ax)
  if strcmp(ax.ZLimMode, 'auto')
    ax.ZLim = [0, 1];
  end
  if strcmp(ax.ZTickMode, 'auto')
    ax.ZTick = [0, 0.5, 1];
  end
  ax.Box = 'off';
end
%=============================================================================
function opts = drawingOptions(args)
  opts = struct('FaceColor', [0.066 0.443 0.745], 'EdgeColor', [0.066 0.443 0.745], ...
    'FaceAlpha', 0.2, 'DensityWidth', 0.9, 'Orientation', 'vertical');
  for k = 1:2:numel(args)
    name = canonicalOptionName(args{k});
    value = args{k + 1};
    switch name
      case 'FaceColor'
        opts.FaceColor = validatecolor(value);
      case 'EdgeColor'
        opts.EdgeColor = validatecolor(value);
      case 'FaceAlpha'
        opts.FaceAlpha = double(value);
      case 'DensityWidth'
        opts.DensityWidth = double(value);
      case 'Orientation'
        opts.Orientation = lower(char(value));
    end
  end
end
%=============================================================================
function tf = isViolinOptionName(value)
  tf = false;
  if ~(ischar(value) || isStringScalar(value))
    return
  end
  try
    canonicalOptionName(value);
    tf = true;
  catch
    tf = false;
  end
end
%=============================================================================
function name = canonicalOptionName(value)
  valid = {'XData', 'YData', 'XDataMode', 'YDataMode', ...
    'FaceColor', 'FaceAlpha', 'EdgeColor', 'LineStyle', 'LineWidth', ...
    'Clipping', 'DensityWidth', 'ColorGroupWidth', 'Orientation', ...
    'ColorGroupLayout', 'DensityDirection', 'DensityScale', ...
    'FaceColorMode', 'EdgeColorMode', 'ColorGroupWidthMode', ...
    'DensityWidthMode', 'EvaluationPoints', 'EvaluationPointsMode', ...
    'DensityValues', 'DensityValuesMode', 'DisplayName', 'Visible', 'HandleVisibility', ...
    'Tag', 'UserData'};
  matches = find(strcmpi(char(value), valid));
  if isempty(matches)
    matches = find(strncmpi(char(value), valid, length(char(value))));
  end
  if isempty(matches)
    error('Nelson:graphics:unsupportedProperty', 'Unsupported "%s" option.', 'violinplot');
  end
  if numel(matches) > 1
    error('Nelson:violinplot:ambiguousProperty', 'Ambiguous violinplot property.');
  end
  name = valid{matches};
end
%=============================================================================
