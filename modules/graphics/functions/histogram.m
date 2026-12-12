%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = histogram(varargin)
  narginchk(1, 1000);
  nargoutchk(0, 1);
  args = convertStringToCharArgs(varargin);
  [parent, args] = parseParent(args);
  ax = ancestor(parent, 'axes');
  nextPlot = '';
  if ~isempty(ax) && isscalar(ax) && isgraphics(ax, 'axes')
    nextPlot = ax.NextPlot;
  end
  [args, timeInfo] = timeHistogramArguments(args);
  [constructorArgs, categoricalInfo] = parseHistogramArguments(parent, args);
  h = nelson.graphics.internal.histogram(constructorArgs{:});
  if ~isempty(categoricalInfo)
    applyCategoricalAxes(parent, h, categoricalInfo);
  end
  if ~isempty(timeInfo)
    applyTimeAxis(h, timeInfo);
  end
  applyStairsEdgeColor(ax, h, args);
  if ~isempty(ax) && any(strcmp(nextPlot, {'replace', 'replaceall'}))
    ax.Box = 'on';
  end
  if nargout == 1
    varargout{1} = h;
  end
end
%=============================================================================
function [args, info] = timeHistogramArguments(args)
  % dates and durations are binned as the numbers their ruler keeps
  info = [];
  if isempty(args) || ~(isa(args{1}, 'datetime') || isa(args{1}, 'duration'))
    return
  end
  X = args{1};
  info = struct('isDate', isa(X, 'datetime'), 'durationFormat', '', 'dateFormat', '', 'unit', '', ...
    'rebin', 'BinMethod', 'orientation', 'vertical');
  if info.isDate
    info.dateFormat = X.Format;
  else
    info.durationFormat = X.Format;
    info.unit = durationStorageUnit(X.Format);
  end
  args{1} = timeNumbers(X, info, 'Data');
  first = 2;
  if numel(args) >= 2 && ~isPropertyName(args{2})
    if isnumeric(args{2}) && isscalar(args{2})
      info.rebin = 'NumBins';
      args = [args(1), {'NumBins'}, args(2:end)];
    else
      args = [args(1), {'BinEdges'}, args(2:end)];
    end
  end
  for k = first:2:numel(args) - 1
    name = char(args{k});
    switch lower(name)
      case {'binedges', 'binlimits', 'binwidth'}
        args{k + 1} = timeNumbers(args{k + 1}, info, name);
        info.rebin = '';
      case 'numbins'
        if ~isempty(info.rebin)
          info.rebin = 'NumBins';
        end
      case 'binmethod'
        info.rebin = '';
      case 'orientation'
        info.orientation = lower(char(args{k + 1}));
    end
  end
end
%=============================================================================
function value = timeNumbers(value, info, name)
  if isnumeric(value) || islogical(value)
    return
  end
  if strcmpi(name, 'BinWidth')
    if ~isa(value, 'duration')
      error('Nelson:graphics:expectedDurationValues', _('Value must be duration values.'));
    end
    if info.isDate
      value = days(value);
    else
      value = durationUnitValue(value, info.unit);
    end
  elseif info.isDate
    if ~isa(value, 'datetime')
      error('Nelson:graphics:expectedDatetimeValues', _('Value must be datetime values.'));
    end
    value = datenum(value);
  else
    if ~isa(value, 'duration')
      error('Nelson:graphics:expectedDurationValues', _('Value must be duration values.'));
    end
    value = durationUnitValue(value, info.unit);
  end
end
%=============================================================================
function applyTimeAxis(h, info)
  axisName = 'x';
  if strcmp(info.orientation, 'horizontal')
    axisName = 'y';
  end
  applyDatetimeAxis(ancestor(h, 'axes'), axisName, info.durationFormat, info.dateFormat);
  % the bins are taken again on whole time units: a value set again unchanged is
  % no change, hence the detour
  switch info.rebin
    case 'BinMethod'
      set(h, 'BinMethod', 'scott');
      set(h, 'BinMethod', 'auto');
    case 'NumBins'
      numBins = h.NumBins;
      set(h, 'NumBins', numBins + 1);
      set(h, 'NumBins', numBins);
  end
end
%=============================================================================
function [parent, args] = parseParent(args)
  if ~isempty(args) && isscalar(args{1}) && (isgraphics(args{1}, 'axes') || isgraphics(args{1}, 'hggroup'))
    parent = newplotTarget(args{1}(1));
    args = args(2:end);
  else
    parent = newplotTarget(graphicsParentProperty(args));
  end
end
%=============================================================================
function [constructorArgs, categoricalInfo] = parseHistogramArguments(parent, args)
  constructorArgs = {};
  categoricalInfo = [];
  if ~isempty(parent)
    constructorArgs = {'Parent', parent};
  end
  if isempty(args)
    error('Nelson:graphics:dataExpected', 'Data expected.');
  end
  if isPropertyName(args{1})
    dataConsumed = false;
  elseif iscategorical(args{1})
    [constructorArgs, categoricalInfo, args] = parseCategoricalHistogram(constructorArgs, args);
    dataConsumed = true;
  else
    constructorArgs = [constructorArgs, {'Data', args{1}}];
    args = args(2:end);
    dataConsumed = true;
  end
  if dataConsumed && isempty(categoricalInfo) && ~isempty(args) && isnumeric(args{1})
    binArgument = args{1};
    args = args(2:end);
    if isscalar(binArgument)
      constructorArgs = [constructorArgs, {'NumBins', binArgument}];
    else
      constructorArgs = [constructorArgs, {'BinEdges', binArgument}];
    end
  end
  if mod(length(args), 2) ~= 0
    error('Nelson:graphics:nameValueArgumentsExpected', 'Name-value arguments expected.');
  end
  constructorArgs = [constructorArgs, args];
end
%=============================================================================
function [constructorArgs, info, args] = parseCategoricalHistogram(constructorArgs, args)
  X = args{1};
  args = args(2:end);
  allCategories = categories(X);
  allCategories = allCategories(:).';
  allCounts = countcats(X);
  allCounts = allCounts(:).';
  if ~isempty(args) && ~isPropertyName(args{1}) && ...
    (iscellstr(args{1}) || isstring(args{1}) || iscategorical(args{1}))
    if iscategorical(args{1})
      cats = categories(args{1});
    else
      cats = cellstr(args{1});
    end
    cats = cats(:).';
    counts = zeros(1, numel(cats));
    for k = 1:numel(cats)
      idx = find(strcmp(allCategories, cats{k}), 1);
      if ~isempty(idx)
        counts(k) = allCounts(idx);
      end
    end
    args = args(2:end);
  else
    cats = allCategories;
    counts = allCounts;
  end
  n = numel(cats);
  edges = 0.5:1:(n + 0.5);
  % the data are kept as the codes of the categories shown
  [~, codes] = ismember(cellstr(X), cats);
  codes = double(reshape(codes, size(X)));
  codes(codes == 0) = NaN;
  constructorArgs = [constructorArgs, {'Categories', cats, ...
    'BinCounts', counts, 'BinEdges', edges, 'Data', codes}];
  info = struct('categories', {cats}, 'n', n);
end
%=============================================================================
function applyCategoricalAxes(parent, h, info)
  if isgraphics(parent, 'axes')
    ax = parent;
  else
    ax = ancestor(h, 'axes');
  end
  if isempty(ax) || ~isgraphics(ax, 'axes')
    return
  end
  % a categorical ruler shows the categories
  if strcmp(h.Orientation, 'horizontal')
    nelson.graphics.internal.axisCategorical(ax, 'y', info.categories);
  else
    nelson.graphics.internal.axisCategorical(ax, 'x', info.categories);
  end
end
%=============================================================================
function applyStairsEdgeColor(ax, h, args)
  % In 'stairs' DisplayStyle the histogram draws only its outline. Give that
  % outline the histogram's automatic series color (the same ColorOrder color a
  % bar-style histogram uses for its face) instead of the default edge color,
  % unless the user asked for a specific EdgeColor.
  if isempty(ax) || ~isscalar(ax) || ~isgraphics(ax, 'axes')
    return
  end
  if ~strcmp(h.DisplayStyle, 'stairs')
    return
  end
  if hasArgument(args, 'EdgeColor')
    return
  end
  colorOrder = ax.ColorOrder;
  if isempty(colorOrder)
    return
  end
  seriesIndex = 1;
  try
    seriesIndex = round(h.SeriesIndex);
  catch
  end
  nbColors = size(colorOrder, 1);
  colorIndex = mod(seriesIndex - 1, nbColors) + 1;
  h.EdgeColor = colorOrder(colorIndex, :);
end
%=============================================================================
function tf = hasArgument(args, name)
  tf = false;
  for k = 1:numel(args)
    if (ischar(args{k}) || isStringScalar(args{k})) && strcmpi(char(args{k}), name)
      tf = true;
      return
    end
  end
end
%=============================================================================
function tf = isPropertyName(value)
  if ~(ischar(value) || isStringScalar(value))
    tf = false;
    return
  end
  names = {'Data', 'BinCounts', 'NumBins', 'BinEdges', 'BinWidth', ...
    'BinMethod', 'BinLimits', 'Normalization', 'FaceColor', 'EdgeColor', ...
    'LineWidth', 'LineStyle', 'BinCountsMode', 'BinLimitsMode', ...
    'Orientation', 'DisplayStyle', 'FaceAlpha', 'EdgeAlpha', ...
    'DisplayName', 'Visible', 'Tag', 'UserData'};
  tf = any(strcmpi(char(value), names));
end
%=============================================================================
