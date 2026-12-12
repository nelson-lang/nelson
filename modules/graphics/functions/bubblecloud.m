%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = bubblecloud(varargin)
  narginchk(1, 1000);
  nargoutchk(0, 1);
  args = convertStringToCharArgs(varargin);
  [chartParent, args] = parseCloudParent(args);
  [sizes, labelData, groupData, groupLevels, source, args] = parseBubbleCloudData(args);
  [opts, chartOptions] = parseBubbleCloudOptions(args);
  if isempty(opts.LegendTitle) && ~isempty(source.GroupVariable)
    opts.LegendTitle = source.GroupVariable;
  end
  % a grouped cloud shows its legend unless told otherwise
  grouped = numel(groupLevels) > 1 || (numel(groupLevels) == 1 && ~isempty(groupLevels{1}));
  if grouped && ~any(strcmpi(chartOptions(1:2:end), 'LegendVisible'))
    chartOptions = [chartOptions, {'LegendVisible', 'on'}];
  end
  % without a parent, the cloud takes the place of the current axes
  placeArgs = {};
  if ~isempty(chartParent)
    placeArgs = {'Parent', cloudParent(chartParent)};
  end
  [placeArgs, replaced, placement] = standaloneChartPlace(placeArgs, 'a bubblecloud');
  h = nelson.graphics.internal.bubblecloud(placeArgs{:}, 'SizeData', sizes(:).', ...
    'LabelData', labelData, 'GroupData', groupData, ...
    'Title', opts.Title, 'LegendTitle', opts.LegendTitle, ...
    'FaceColor', opts.FaceColor, 'EdgeColor', opts.EdgeColor, ...
    'SourceTable', source.Table, 'SizeVariable', source.SizeVariable, ...
    'LabelVariable', source.LabelVariable, 'GroupVariable', source.GroupVariable, ...
    chartOptions{:});
  if ~isempty(replaced)
    delete(replaced);
  end
  if ~isempty(placement)
    set(h, placement{:});
  end
  % the axes that draws the cloud belongs to the cloud only
  fig = ancestor(h, 'figure');
  ax = axes('Parent', fig);
  ax.UserData = struct('GroupLevels', {groupLevels});
  title(ax, opts.Title);
  bubblecloudDraw(h, ax);
  set(h, 'Children', ax);
  removeBubbleCloudAxesFromFigure(fig, ax);
  fig.CurrentAxes = h;
  if nargout == 1
    varargout{1} = h;
  end
end
%=============================================================================
function removeBubbleCloudAxesFromFigure(parent, ax)
  if isempty(parent) || ~isgraphics(parent, 'figure')
    return
  end
  children = get(parent, 'Children');
  keptChildren = [];
  for k = 1:numel(children)
    if ~isequal(children(k), ax)
      keptChildren = [keptChildren children(k)];
    end
  end
  set(parent, 'Children', keptChildren);
end
%=============================================================================
function [parent, args] = parseCloudParent(args)
  parent = [];
  if ~isempty(args) && isscalar(args{1}) && isgraphics(args{1})
    parent = args{1};
    args = args(2:end);
  end
end
%=============================================================================
function parent = cloudParent(parent)
  if isempty(parent)
    parent = gcf();
  elseif isgraphics(parent, 'axes')
    error('Nelson:bubblecloud:bubbleCloudCannotBeA', 'BubbleCloud cannot be a child of Axes.');
  elseif isgraphics(parent, 'figure') || isgraphics(parent, 'uipanel') || isgraphics(parent, 'uitab') ...
      || isgraphics(parent, 'uibuttongroup') || isgraphics(parent, 'tiledlayout')
    return
  else
    error('Nelson:bubblecloud:invalidParent', 'Invalid parent.');
  end
end
%=============================================================================
function [sizes, labelData, groupData, groupLevels, source, args] = parseBubbleCloudData(args)
  % labelData and groupData keep the values given, as rows: no label and no
  % group when none is given
  labelData = strings(1, 0);
  groupData = zeros(1, 0);
  groups = {};
  groupLevels = {};
  source = struct('Table', [], 'SizeVariable', '', 'LabelVariable', '', 'GroupVariable', '');
  if isempty(args)
    error('Nelson:bubblecloud:bubbleSizeDataExpected', 'Bubble size data expected.');
  end
  if (istable(args{1}) || istimetable(args{1})) && numel(args) >= 2
    tbl = args{1};
    source.Table = tbl;
    source.SizeVariable = args{2};
    [sizes, sizeName] = graphicsTableVariable(tbl, args{2});
    source.SizeVariable = sizeName;
    args = args(3:end);
    if ~isempty(args) && ~isBubbleCloudPropertyName(args{1})
      source.LabelVariable = args{1};
      [labelValues, labelName] = graphicsTableVariable(tbl, args{1});
      source.LabelVariable = labelName;
      graphicsLabelsFromValue(labelValues, numel(sizes));
      labelData = reshape(labelValues, 1, []);
      args = args(2:end);
    end
    if ~isempty(args) && ~isBubbleCloudPropertyName(args{1})
      source.GroupVariable = args{1};
      [groupValues, groupName] = graphicsTableVariable(tbl, args{1});
      source.GroupVariable = groupName;
      groups = graphicsLabelsFromValue(groupValues, numel(sizes));
      groupLevels = groupLevelsFromValue(groupValues, groups);
      groupData = reshape(groupValues, 1, []);
      args = args(2:end);
    end
  elseif istable(args{1}) || istimetable(args{1})
    error('Nelson:bubblecloud:bubbleSizeDataExpected', 'Bubble size data expected.');
  else
    sizes = args{1};
    args = args(2:end);
    if ~isempty(args) && ~isBubbleCloudPropertyName(args{1})
      graphicsLabelsFromValue(args{1}, numel(sizes));
      labelData = reshape(args{1}, 1, []);
      args = args(2:end);
    end
    if ~isempty(args) && ~isBubbleCloudPropertyName(args{1})
      groups = graphicsLabelsFromValue(args{1}, numel(sizes));
      groupLevels = groupLevelsFromValue(args{1}, groups);
      groupData = reshape(args{1}, 1, []);
      args = args(2:end);
    end
  end
  if isempty(groups)
    groups = repmat({''}, numel(sizes), 1);
  end
  if isempty(groupLevels)
    groupLevels = uniqueStable(groups);
  end
  if ~isnumeric(sizes)
    error('Nelson:validators:mustBeNumeric', '%s must be numeric.', 'Bubble sizes');
  end
  if ~isvector(sizes)
    error('Nelson:validators:mustBeVector', '%s must be a vector.', 'Bubble sizes');
  end
  sizes = double(sizes(:));
end
%=============================================================================
function levels = groupLevelsFromValue(value, groups)
  if exist('iscategorical', 'file') && iscategorical(value)
    levels = categories(value);
    levels = levels(:);
    present = false(size(levels));
    for k = 1:numel(levels)
      present(k) = any(strcmp(groups, levels{k}));
    end
    levels = levels(present);
  else
    levels = uniqueStable(groups);
  end
end
%=============================================================================
function [opts, chartOptions] = parseBubbleCloudOptions(args)
  % options read here, and chart properties passed on as they are
  defaultEdgeColor = graphicsDefaultEdgeColor();
  opts = struct('Title', '', 'LegendTitle', '', 'FaceColor', 'flat', 'EdgeColor', defaultEdgeColor);
  chartOptions = {};
  if rem(length(args), 2) ~= 0
    error('Nelson:graphics:nameValueArgumentsExpected', 'Name-value arguments expected.');
  end
  for k = 1:2:length(args)
    name = lower(char(args{k}));
    value = args{k + 1};
    switch name
      case 'title'
        opts.Title = value;
      case 'legendtitle'
        opts.LegendTitle = value;
      case 'facecolor'
        opts.FaceColor = value;
      case 'edgecolor'
        opts.EdgeColor = validateEdgeColor(value);
      case {'fontcolor', 'fontname', 'fontsize', 'colororder', 'facealpha', 'legendvisible', ...
          'maxdisplaybubbles', 'positionconstraint', 'units', 'position', 'innerposition', ...
          'outerposition'}
        chartOptions = [chartOptions, {args{k}, value}];
      case 'parent'
        error('Nelson:bubblecloud:parentBeforeData', 'Parent must be specified before data.');
      case {'sizedata', 'labeldata', 'groupdata'}
        error('Nelson:bubblecloud:dataPropertiesAreSet', 'Data properties are set from input arguments.');
      otherwise
        error('Nelson:graphics:unsupportedProperty', 'Unsupported "%s" option.', 'bubblecloud');
    end
  end
end
%=============================================================================
% EdgeColor: 'flat', 'none' or a color.
function value = validateEdgeColor(value)
  if (ischar(value) || isStringScalar(value)) && any(strcmpi(char(value), {'flat', 'none'}))
    value = lower(char(value));
  else
    value = validatecolor(value);
  end
end
%=============================================================================
function tf = isBubbleCloudPropertyName(value)
  tf = false;
  if ~(ischar(value) || isStringScalar(value))
    return
  end
  tf = any(strcmpi(char(value), {'Title', 'LegendTitle', 'FaceColor', 'EdgeColor', ...
    'Parent', 'SizeData', 'LabelData', 'GroupData', 'Position', 'InnerPosition', ...
    'OuterPosition', 'Units', 'SourceTable', 'SizeVariable', 'LabelVariable', 'GroupVariable', ...
    'FontColor', 'FontName', 'FontSize', 'ColorOrder', 'FaceAlpha', 'LegendVisible', ...
    'MaxDisplayBubbles', 'PositionConstraint'}));
end
%=============================================================================
function levels = uniqueStable(values)
  levels = {};
  for k = 1:numel(values)
    if ~any(strcmp(values{k}, levels))
      levels{end + 1, 1} = values{k};
    end
  end
end
%=============================================================================
