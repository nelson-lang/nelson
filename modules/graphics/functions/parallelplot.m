%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = parallelplot(varargin)
  narginchk(1, 1000);
  nargoutchk(0, 1);
  args = convertStringToCharArgs(varargin);
  [parent, args] = parseParent(args);
  [data, columns, labels, sourceTable, coordinateVariables, args] = parseParallelData(args);
  opts = parseParallelOptions(args, labels, sourceTable);
  ax = createParallelAxes(parent);
  chartArgs = parallelPlotProperties(data, columns, sourceTable, coordinateVariables, opts);
  group = nelson.graphics.internal.parallelplot('Parent', ax, chartArgs{:});
  parallelplotDraw(group, ~isempty(opts.Color), ax);
  if nargout == 1
    varargout{1} = group;
  end
end
%=============================================================================
function [parent, args] = parseParent(args)
  parent = [];
  if ~isempty(args) && isscalar(args{1}) && isgraphics(args{1}, 'axes')
    error('Nelson:parallelplot:parallelCoordinatesPlotCannotBeA', 'ParallelCoordinatesPlot cannot be a child of Axes.');
  end
  if ~isempty(args) && isscalar(args{1}) && isgraphics(args{1}, 'figure')
    parent = args{1};
    args = args(2:end);
  end
end
%=============================================================================
function [data, columns, labels, sourceTable, coordinateVariables, args] = parseParallelData(args)
  if isempty(args)
    error('Nelson:graphics:dataExpected', 'Data expected.');
  end
  source = args{1};
  args = args(2:end);
  labels = {};
  columns = [];
  sourceTable = [];
  coordinateVariables = {};
  if istable(source) || istimetable(source)
    sourceTable = source;
    variables = {};
    if ~isempty(args) && isTableVariableSelector(args{1}) && ~isParallelPropertyName(args{1})
      error('Nelson:parallelplot:specifyTheGroupVariableUsing', ...
        'Specify the ''GroupVariable'' using a property name and value pair.');
    end
    [variables, args] = extractCoordinateVariables(args, variables);
    % given, the variables keep the form they were given in; left out, they are
    % the variables taken from the table
    [data, labels, ~, taken] = parallelplotTableColumns(source, variables);
    coordinateVariables = variables;
    if isempty(variables)
      coordinateVariables = taken;
    end
  elseif isnumeric(source) || islogical(source)
    data = double(source);
    % the data is kept whole; CoordinateData holds the indices of the columns drawn
    [columns, labels, args] = extractCoordinateData(data, args);
  else
    error('Nelson:parallelplot:numericMatrixOrExpected', 'Numeric matrix or table expected.');
  end
  if ~ismatrix(data) || isempty(data)
    error('Nelson:parallelplot:invalidData', 'Data must be a nonempty matrix.');
  end
  [columns, labels] = defaultColumns(data, columns, labels, sourceTable);
end
%=============================================================================
function [columns, labels] = defaultColumns(data, columns, labels, sourceTable)
  % left out, every column is drawn; the columns of a matrix are labeled by their indices
  if isempty(columns)
    columns = 1:size(data, 2);
  end
  if isempty(labels) && isempty(sourceTable)
    labels = defaultLabels(columns);
  end
end
%=============================================================================
function opts = parseParallelOptions(args, labels, sourceTable)
  opts = struct('CoordinateTickLabels', {labels}, 'GroupData', [], ...
    'GroupVariable', [], ...
    'DataNormalization', 'range', 'LineWidth', 1, 'LineStyle', '-', ...
    'LineAlpha', 0.7, 'MarkerStyle', 'none', 'MarkerSize', 6, 'Jitter', 0.1, ...
    'LegendTitle', '', 'CoordinateLabel', '', 'DataLabel', '', ...
    'LegendVisible', '', 'Title', '', 'FontName', 'Helvetica', 'FontSize', 10, ...
    'FontSizeGiven', false, 'Color', []);
  if rem(length(args), 2) ~= 0
    error('Nelson:graphics:nameValueArgumentsExpected', 'Name-value arguments expected.');
  end
  for k = 1:2:length(args)
    name = lower(char(args{k}));
    value = args{k + 1};
    switch name
      case 'coordinateticklabels'
        opts.CoordinateTickLabels = normalizeLabels(value, labelCount(labels));
      case 'groupdata'
        opts.GroupData = value(:);
      case 'groupvariable'
        if isempty(sourceTable)
          error('Nelson:parallelplot:groupVariableIsSupportedOnly', 'GroupVariable is supported only for table input.');
        end
        [groupValues, groupName] = graphicsTableVariable(sourceTable, value);
        opts.GroupVariable = groupName;
        opts.GroupData = groupValues(:);
      case 'datanormalization'
        opts.DataNormalization = validateNormalization(value);
      case 'linewidth'
        opts.LineWidth = validateLineWidth(value);
      case 'linestyle'
        opts.LineStyle = convertTextValue(value);
      case 'linealpha'
        opts.LineAlpha = validateScalar(value, 'LineAlpha');
      case 'markerstyle'
        opts.MarkerStyle = convertTextValue(value);
      case 'markersize'
        opts.MarkerSize = validateScalar(value, 'MarkerSize');
      case 'jitter'
        opts.Jitter = validateScalar(value, 'Jitter');
      case 'legendtitle'
        opts.LegendTitle = convertTextValue(value);
      case 'coordinatelabel'
        opts.CoordinateLabel = convertTextValue(value);
      case 'datalabel'
        opts.DataLabel = convertTextValue(value);
      case 'legendvisible'
        opts.LegendVisible = validateOnOff(value);
      case 'title'
        opts.Title = convertTextValue(value);
      case 'fontname'
        opts.FontName = convertTextValue(value);
      case 'fontsize'
        opts.FontSize = validateScalar(value, 'FontSize');
        opts.FontSizeGiven = true;
      case 'color'
        opts.Color = value;
      otherwise
        error('Nelson:graphics:unsupportedProperty', 'Unsupported "%s" option.', 'parallelplot');
    end
  end
end
%=============================================================================
function ax = createParallelAxes(parent)
  if isempty(parent)
    ax = newplot();
  elseif isgraphics(parent, 'hggroup')
    ax = ancestor(parent, 'axes');
  else
    ax = newplot(parent);
  end
end
%=============================================================================
function args = parallelPlotProperties(data, columns, sourceTable, coordinateVariables, opts)
  args = {'Data', data, ...
    'GroupData', opts.GroupData, ...
    'CoordinateData', columns, ...
    'Color', plotColor(opts), ...
    'CoordinateTickLabels', opts.CoordinateTickLabels, ...
    'DataNormalization', opts.DataNormalization, ...
    'LineWidth', opts.LineWidth, ...
    'LineStyle', opts.LineStyle, ...
    'LineAlpha', opts.LineAlpha, ...
    'MarkerStyle', opts.MarkerStyle, ...
    'MarkerSize', opts.MarkerSize, ...
    'Jitter', opts.Jitter, ...
    'LegendTitle', opts.LegendTitle, ...
    'CoordinateLabel', opts.CoordinateLabel, ...
    'DataLabel', opts.DataLabel, ...
    'Title', opts.Title, ...
    'FontName', opts.FontName};
  % a FontSize left out follows the size of the figure
  if opts.FontSizeGiven
    args = [args, {'FontSize', opts.FontSize}];
  end
  if ~isempty(sourceTable)
    args = [args, {'SourceTable', sourceTable}];
  end
  if ~isempty(coordinateVariables)
    args = [args, {'CoordinateVariables', coordinateVariables}];
  end
  if ~isempty(opts.GroupVariable)
    args = [args, {'GroupVariable', opts.GroupVariable}];
  end
  % left out, the legend shows when the rows are grouped
  if ~isempty(opts.LegendVisible)
    args = [args, {'LegendVisible', opts.LegendVisible, 'LegendVisibleMode', 'manual'}];
  end
end
%=============================================================================
function color = plotColor(opts)
  if isempty(opts.Color)
    color = [0.066 0.443 0.745];
  else
    color = validatecolor(opts.Color);
  end
end
%=============================================================================
function tf = isTableVariableSelector(value)
  tf = ischar(value) || iscellstr(value) || isstring(value);
  tf = tf && ~isempty(value);
end
%=============================================================================
function tf = isParallelPropertyName(value)
  if ~(ischar(value) || isStringScalar(value))
    tf = false;
    return
  end
  names = {'CoordinateVariables', 'CoordinateData', 'CoordinateTickLabels', ...
    'GroupData', 'GroupVariable', 'DataNormalization', 'LineWidth', ...
    'LineStyle', 'LineAlpha', 'MarkerStyle', 'MarkerSize', 'Jitter', ...
    'LegendTitle', 'CoordinateLabel', 'DataLabel', 'LegendVisible', ...
    'Title', 'FontName', 'FontSize', 'Color'};
  tf = any(strcmpi(char(value), names));
end
%=============================================================================
function [variables, args] = extractCoordinateVariables(args, variables)
  index = findPropertyIndex(args, 'CoordinateVariables');
  if index == 0
    return
  end
  selector = args{index + 1};
  if isnumeric(selector) || islogical(selector)
    % variables given by their indices or by a mask
    variables = selector;
  else
    variables = normalizeVariableNames(selector);
  end
  args(index:index + 1) = [];
end
%=============================================================================
function [columns, labels, args] = extractCoordinateData(data, args)
  columns = [];
  labels = {};
  index = findPropertyIndex(args, 'CoordinateData');
  if index == 0
    return
  end
  columns = args{index + 1};
  if ~isnumeric(columns) && ~islogical(columns)
    error('Nelson:parallelplot:invalidCoordinateData', '%s must be a numeric vector.', 'CoordinateData');
  end
  columns = double(columns(:)');
  if any(columns < 1 | columns > size(data, 2) | columns ~= fix(columns))
    error('Nelson:graphics:invalidCoordinateData', 'Value must be a vector of column indices of the data.');
  end
  labels = defaultLabels(columns);
  args(index:index + 1) = [];
end
%=============================================================================
function index = findPropertyIndex(args, name)
  index = 0;
  if rem(length(args), 2) ~= 0
    return
  end
  for k = 1:2:length(args)
    if ischar(args{k}) && strcmpi(args{k}, name)
      index = k;
    end
  end
end
%=============================================================================
function names = normalizeVariableNames(names)
  if ischar(names)
    names = {names};
  elseif isstring(names)
    names = reshape(cellstr(names), size(names));
  elseif iscellstr(names)
  else
    error('Nelson:graphics:invalidVariableNames', 'Variable names must be character vectors or strings.');
  end
end
%=============================================================================
function n = labelCount(labels)
  % a text array holds a label a row
  if ischar(labels)
    n = size(labels, 1);
  else
    n = numel(labels);
  end
end
%=============================================================================
function labels = defaultLabels(columns)
  % the column numbers, one a row of a text array
  labels = char(arrayfun(@num2str, columns, 'UniformOutput', false));
end
%=============================================================================
function labels = normalizeLabels(value, expectedCount)
  % a text array is kept as given: a label a row, repeated when there are fewer rows
  % than coordinates
  if isstring(value)
    labels = cellstr(value(:));
  elseif ischar(value)
    labels = value;
    return
  elseif iscellstr(value)
    labels = value(:);
  else
    error('Nelson:parallelplot:invalidCoordinateLabels', 'Coordinate labels must be text.');
  end
  if numel(labels) ~= expectedCount
    error('Nelson:parallelplot:invalidNumberOfCoordinate', ...
      'Number of coordinate labels must match the number of variables.');
  end
end
%=============================================================================
function value = convertTextValue(value)
  if isStringScalar(value)
    value = convertStringsToChars(value);
  end
  if ~ischar(value)
    error('Nelson:graphics:textValueExpected', 'Text value expected.');
  end
end
%=============================================================================
function value = validateNormalization(value)
  value = lower(char(value));
  if ~(strcmp(value, 'range') || strcmp(value, 'none'))
    error('Nelson:parallelplot:invalidDataNormalization', 'DataNormalization must be ''range'' or ''none''.');
  end
end
%=============================================================================
function value = validateLineWidth(value)
  if ~isnumeric(value) || ~isscalar(value) || value <= 0
    error('Nelson:graphics:mustBePositiveScalar', '%s must be a positive scalar.', 'LineWidth');
  end
end
%=============================================================================
function value = validateScalar(value, name)
  if ~isnumeric(value) || ~isscalar(value)
    error('Nelson:graphics:mustBeNumericScalar', '%s must be a numeric scalar.', name);
  end
end
%=============================================================================
function value = validateOnOff(value)
  value = convertTextValue(value);
  if ~(strcmp(value, 'on') || strcmp(value, 'off'))
    error('Nelson:graphics:invalidOnOffValue', 'Value must be ''on'' or ''off''.');
  end
end
%=============================================================================
