%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = line(varargin)
  nargoutchk(0, 1);
  inputArguments = convertStringToCharArgs(varargin);
  if (nargin == 0)
    ax = gca();
    handle = line(ax, 'XData', [0 1], 'YData', [0 1]);
    ax.XLim = [0 inf];
    ax.YLim = [0 inf];
    if (nargout > 0)
      varargout{1} = handle;
    end
    return
  end
  if (length(inputArguments) > 0 && isscalar(inputArguments{1}) && (isgraphics(inputArguments{1}, 'axes') || isgraphics(inputArguments{1}, 'hggroup') || isgraphics(inputArguments{1}, 'hgtransform')))
    ax = inputArguments{1};
    inputArguments = inputArguments(2:end);
  else
    ax = [];
  end
  [ax, inputArguments] = extractParentProperty(ax, inputArguments);
  % empty coordinates draw nothing: no axes is created and the properties are not read
  if hasEmptyValue(inputArguments) && positionalDataIsEmpty(inputArguments)
    if (nargout > 0)
      varargout{1} = nelson.graphics.internal.emptyGraphicsArray('line');
    end
    return
  end
  % the current axes is only the fallback: asking for it can create one
  if isempty(ax)
    ax = gca();
    if isgraphics(ax, 'heatmap')
      error('Nelson:heatmap:invalidChild', 'A heatmap cannot hold a %s.', 'line');
    end
    if isgraphics(ax, 'parallelplot')
      error('Nelson:parallelplot:invalidChild', 'A parallelplot cannot hold a %s.', 'line');
    end
  end

  % Given data without a Color, line takes the next color of the axes ColorOrder and
  % advances the shared index; the name-value form keeps the default color. The
  % ColorOrder lives on the axes, so an hggroup parent resolves to its ancestor.
  colorAxes = ax;
  if isgraphics(ax, 'hggroup') || isgraphics(ax, 'hgtransform')
    colorAxes = ancestor(ax, 'axes');
  end
  needsColor = ~hasColorProperty(inputArguments) && ~isempty(colorAxes) && isgraphics(colorAxes, 'axes');

  xIsDate = false;
  xDurationFormat = '';
  xDateFormat = '';
  yIsDate = false;
  yDurationFormat = '';
  yDateFormat = '';
  if isempty(inputArguments) || ischar(inputArguments{1})
    seriesArgs = outsideSeriesArgs(inputArguments, colorAxes);
    handle = nelson.graphics.internal.line('Parent', ax, 'Primitive', 'on', seriesArgs{:}, ...
      inputArguments{:});
  elseif (numel(inputArguments) == 2)
    [x, xIsDate, xDurationFormat, xDateFormat] = datetimeToSerial(inputArguments{1});
    [y, yIsDate, yDurationFormat, yDateFormat] = datetimeToSerial(inputArguments{2});
    handle = createLineColumns(ax, colorAxes, needsColor, x, y, ones(0, 1), {});
  elseif (numel(inputArguments) >= 3)
    [x, xIsDate, xDurationFormat, xDateFormat] = datetimeToSerial(inputArguments{1});
    [y, yIsDate, yDurationFormat, yDateFormat] = datetimeToSerial(inputArguments{2});
    inputArguments = inputArguments(3:end);
    if isnumeric(inputArguments{1})
      z = inputArguments{1};
      inputArguments = inputArguments(2:end);
    else
      z = ones(0, 1);
    end
    handle = createLineColumns(ax, colorAxes, needsColor, x, y, z, inputArguments);
  else
    error('Nelson:graphics:invalidInputArguments', 'Invalid input arguments.');
  end
  if xIsDate
    applyDatetimeAxis(ax, 'x', xDurationFormat, xDateFormat);
  end
  if yIsDate
    applyDatetimeAxis(ax, 'y', yDurationFormat, yDateFormat);
  end
  if (nargout > 0)
    varargout{1} = handle;
  end
end
%=============================================================================
function tf = positionalDataIsEmpty(inputArguments)
  % True when the X, Y and Z arguments are all empty; also checks their types and sizes.
  tf = false;
  nbArguments = numel(inputArguments);
  if (nbArguments < 2)
    return
  end
  first = inputArguments{1};
  if ischar(first)
    return
  end
  nbData = 2;
  if (nbArguments >= 3)
    third = inputArguments{3};
    if isnumeric(third)
      nbData = 3;
    end
  end
  tf = lineDataIsEmpty(inputArguments(1:nbData));
end
%=============================================================================
function colorArgs = nextColorArgs(colorAxes, needsColor)
  if needsColor
    colorArgs = {'Color', getColorAndUpdateIndex(colorAxes), 'ColorMode', 'auto'};
  else
    colorArgs = {};
  end
end
%=============================================================================
function handle = createLineColumns(ax, colorAxes, needsColor, x, y, z, extraArgs)
  % When the data are matrices, line draws one object per column (a vector is a
  % single line and is shared across the columns of a matrix partner), matching
  % the reference. Each column takes the next color of the axes ColorOrder when
  % no explicit Color was given.
  n = max([lineColumnCount(x), lineColumnCount(y), lineColumnCount(z)]);
  has3D = ~isempty(z);
  handle = gobjects(n, 1);
  for k = 1:n
    xk = lineColumn(x, k);
    yk = lineColumn(y, k);
    colorArgs = nextColorArgs(colorAxes, needsColor);
    if has3D
      zk = lineColumn(z, k);
      handle(k) = nelson.graphics.internal.line('Parent', ax, 'Primitive', 'on', ...
        'XData', xk, 'YData', yk, 'ZData', zk, ...
        colorArgs{:}, extraArgs{:});
    else
      handle(k) = nelson.graphics.internal.line('Parent', ax, 'Primitive', 'on', 'XData', xk, 'YData', yk, ...
        colorArgs{:}, extraArgs{:});
    end
  end
end
%=============================================================================
function n = lineColumnCount(v)
  if isempty(v) || isvector(v)
    n = 1;
  else
    n = size(v, 2);
  end
end
%=============================================================================
function col = lineColumn(v, k)
  if isempty(v) || isvector(v)
    col = v;
  else
    col = v(:, k);
  end
end
%=============================================================================
function args = outsideSeriesArgs(inputArguments, colorAxes)
  % the name-value form takes no place in the color cycle and keeps the default color;
  % a series index given without a color picks its row of the ColorOrder
  args = {};
  hasColor = hasColorProperty(inputArguments);
  seriesIndex = propertyValue(inputArguments, 'SeriesIndex');
  if isempty(seriesIndex)
    args = {'SeriesIndex', 'none'};
    if ~hasColor
      args = [args, {'Color', graphicsDefaultEdgeColor(), 'ColorMode', 'auto'}];
    end
  elseif ~hasColor
    args = seriesColorArgs(seriesIndex, colorAxes);
  end
end
%=============================================================================
function args = seriesColorArgs(seriesIndex, colorAxes)
  args = {};
  if ~(isnumeric(seriesIndex) && isscalar(seriesIndex) && seriesIndex >= 1)
    return
  end
  if isgraphics(colorAxes, 'axes') && ~isempty(colorAxes.ColorOrder)
    colorOrder = colorAxes.ColorOrder;
    row = mod(floor(seriesIndex) - 1, size(colorOrder, 1)) + 1;
    args = {'Color', colorOrder(row, :), 'ColorMode', 'auto'};
  end
end
%=============================================================================
function value = propertyValue(inputArguments, name)
  value = [];
  for k = 1:2:(numel(inputArguments) - 1)
    if ischar(inputArguments{k}) && strcmpi(inputArguments{k}, name)
      value = inputArguments{k + 1};
    end
  end
end
%=============================================================================
function tf = hasColorProperty(inputArguments)
  tf = false;
  for k = 1:length(inputArguments)
    if ischar(inputArguments{k}) && strcmpi(inputArguments{k}, 'Color')
      tf = true;
      return
    end
  end
end
%=============================================================================
function [parent, inputArguments] = extractParentProperty(parent, inputArguments)
  parentIndex = [];
  for k = 1:(length(inputArguments) - 1)
    if ischar(inputArguments{k}) && strcmpi(inputArguments{k}, 'Parent')
      parentIndex = k;
    end
  end
  if ~isempty(parentIndex)
    parent = inputArguments{parentIndex + 1};
    inputArguments(parentIndex:parentIndex + 1) = [];
  end
end
%=============================================================================
