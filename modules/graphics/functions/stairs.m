%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = stairs(varargin)
  nargoutchk(0, 2);
  if (nargout == 2)
    narginchk(1, 2);
    [xb, yb] = stairsImplementation(varargin{:});
    varargout{1} = xb;
    varargout{2} = yb;
  else
    narginchk(1, 20);
    h = stairsPlot(varargin{:});
    if (nargout == 1)
      varargout{1} = h;
    end
  end
end
%=============================================================================
function [XB, YB] = stairsImplementation(varargin)
  [X, Y] = prepareXY(varargin{:});

  [m, n] = size(Y);
  if ((m == 1) && (n > 1))
    X = X';
    Y = Y';
    [m, n] = size(Y);
  end

  r = 2 * m - 1;
  c = n;

  XB = zeros(r, c);
  YB = XB;

  idxA = 1:2:2 * m;
  idxB = 2:2:2 * (m - 1);
  XB(idxA, :) = X;
  XB(idxB, :) = X(2:end, :);

  idxA = 1:2:r;
  YB(idxA, :) = Y;
  YB(idxB, :) = Y(1:(end - 1), :);
end
%=============================================================================
function [X, Y] = prepareXY(varargin)
  if (nargin == 1)
    Y = varargin{1};
    if ndims(Y) > 2
      error('Nelson:stairs:invalidY', 'Y must be a vector or matrix.');
    end
    if isvector(Y)
      X = 1:length(Y);
      X = reshape(X, size(Y));
    else
      [m, n] = size(Y);
      X = [1:m]';
      X = repmat(X, 1, n);
    end
  else
    Y = varargin{2};
    if ndims(Y) > 2
      error('Nelson:stairs:invalidY', 'Y must be a vector or matrix.');
    end
    X = varargin{1};

    if (isvector(X) && isvector(Y))
      X = reshape(X, length(X), 1);
      Y = reshape(Y, length(Y), 1);
    elseif (isvector(X) && ~isvector(Y))
      if (isrow(X))
        error('Nelson:dimagree:dimensionsDoNotMatch', 'Dimensions do not match.');
      end
      [mx, nx] = size(X);
      [my, ny] = size(Y);
      if ((nx == 1) && (mx == my))
        X = repmat(X, 1, ny);
      end
    elseif (~isvector(X) && isvector(Y))
      [mx, nx] = size(X);
      [my, ny] = size(Y);
      if ((ny == 1) && (mx == my))
        Y = repmat(Y, 1, nx);
      end
    end

    if (~isempty(find([size(X) == size(Y)] == 0)))
      error('Nelson:dimagree:dimensionsDoNotMatch', 'Dimensions do not match.');
    end
  end
end
%=============================================================================
function h = stairsPlot(varargin)
  inputArguments = varargin;
  if (isscalar(inputArguments{1}) && (isgraphics(inputArguments{1}, 'axes') || isgraphics(inputArguments{1}, 'hggroup')))
    target = inputArguments{1};
    inputArguments = inputArguments(2:end);
  else
    [target, inputArguments] = graphicsExtractParentProperty(inputArguments);
  end
  if isempty(inputArguments)
    error('Nelson:notEnoughInputs', 'Not enough input arguments.');
  end
  nbInputArguments = length(inputArguments);
  % data and properties are checked before the axes is prepared
  [inputArguments{1}, xIsDate, xDurationFormat, xDateFormat] = datetimeToSerial(inputArguments{1});
  yIsDate = false;
  yDurationFormat = '';
  yDateFormat = '';
  if nbInputArguments > 1
    [inputArguments{2}, yIsDate, yDurationFormat, yDateFormat] = datetimeToSerial(inputArguments{2});
  end
  % The stair object stores the RAW data points and builds the staircase at
  % paint time (matching expected behavior), so we pass X/Y through prepareXY only.
  % xAuto marks the single-argument form where X is the auto sample index.
  if nbInputArguments > 1 && isnumeric(inputArguments{1}) && isnumeric(inputArguments{2})
    [X, Y] = prepareXY(inputArguments{1}, inputArguments{2});
    inputArguments = inputArguments(3:end);
    xAuto = false;
  elseif isnumeric(inputArguments{1})
    % Single data argument: the lone series is the Y axis, so a datetime
    % detected as the first argument actually maps to the Y axis.
    yIsDate = xIsDate;
    yDurationFormat = xDurationFormat;
    yDateFormat = xDateFormat;
    xIsDate = false;
    xDurationFormat = '';
    xDateFormat = '';
    [X, Y] = prepareXY(inputArguments{1});
    inputArguments = inputArguments(2:end);
    xAuto = true;
  else
    error('Nelson:stairs:wrongNumberOfOutputArguments', 'Wrong number of output arguments.');
  end
  [lineProperties, visibleExplicit] = stairsLineProperties(inputArguments);
  setBox = newplotResetsAxes(target);
  parent = newplotTarget(target);
  if setBox
    applyNewplotAxesBox(parent);
  end
  % one object per column: data without columns draw nothing on the prepared axes
  h = stairsPlotXY(X, Y, parent, lineProperties, xAuto);
  if ~visibleExplicit && ~isempty(h)
    h.Visible = 'on';
  end
  if xIsDate
    applyDatetimeAxis(parent, 'x', xDurationFormat, xDateFormat);
  end
  if yIsDate
    applyDatetimeAxis(parent, 'y', yDurationFormat, yDateFormat);
  end
end
%=============================================================================
function [lineProperties, visibleExplicit] = stairsLineProperties(inputArguments)
  % Builds the line properties from the line specification and the property pairs.
  [lineSpec, lineProperties, visibleExplicit] = parseStairsLineArguments(inputArguments);
  graphicsCheckParentProperty(lineProperties);
  if ~isempty(lineSpec)
    [lineStyle, colorSpec, markerSpec, msg] = colstyle(lineSpec, 'plot', false);
    if ~isempty(msg)
      error('Nelson:stairs:invalidLineSpec', msg.message);
    end
    lineProperties = completeStairsLineProperties(colorSpec, markerSpec, lineStyle, lineProperties);
  end
end
%=============================================================================
function [lineSpec, propertiesList, visibleExplicit] = parseStairsLineArguments(inputArguments)
  lineSpec = '';
  visibleExplicit = false;
  propertyIndex = 0;
  nbInputArguments = length(inputArguments);
  if (nbInputArguments >= 2)
    propertyIndex = nbInputArguments - 1;
    keepScanning = true;
    while ((propertyIndex >= 1) && keepScanning)
      keepScanning = ischar(inputArguments{propertyIndex}) ...
        && isValidGraphicsProperty('line', inputArguments{propertyIndex});
      if keepScanning
        propertyIndex = propertyIndex - 2;
      end
    end
    propertyIndex = propertyIndex + 2;
  end
  propertiesList = {};
  if ((propertyIndex > 0) && (propertyIndex <= nbInputArguments))
    propertiesList = inputArguments(propertyIndex:end);
    inputArguments(propertyIndex:end) = [];
  end
  if (length(inputArguments) > 1)
    error('Nelson:stairs:invalidLineSpec', 'Invalid LineSpec string.');
  end
  if ~isempty(inputArguments)
    lineSpec = inputArguments{1};
  end
  for k = 1:2:(length(propertiesList) - 1)
    if ischar(propertiesList{k}) && strcmpi(propertiesList{k}, 'Visible')
      visibleExplicit = true;
    end
  end
end
%=============================================================================
function q = completeStairsLineProperties(colorSpec, markerSpec, lineStyle, propertiesList)
  if isempty(lineStyle)
    lineStyle = 'none';
  end
  if strcmp(colorSpec, '')
    q = {'Marker', markerSpec, 'LineStyle', lineStyle, propertiesList{:}};
  else
    q = {'Color', colorSpec, 'Marker', markerSpec, 'LineStyle', lineStyle, propertiesList{:}};
  end
end
%=============================================================================
function h = stairsPlotXY(X, Y, parent, lineProperties, xAuto)
  h = [];
  if (isvector(X))
    X = X(:);
  end
  if (isvector(Y))
    Y = Y(:);
  end
  for i = 1:size(Y, 2)
    h = [h; stairsPlotVector(parent, X(:, i), Y(:, i), lineProperties, xAuto)];
  end
  if isempty(h)
    h = nelson.graphics.internal.emptyGraphicsArray('stair');
  end
end
%=============================================================================
function h = stairsPlotVector(parent, x, y, lineProperties, xAuto)
  if isgraphics(parent, 'hggroup')
    ax = ancestor(parent, 'axes');
  else
    ax = parent;
  end
  [lineStyle, marker] = getLineStyleAndUpdateIndex(ax);
  color = getColorAndUpdateIndex(ax);
  if (~any(strcmp(lineProperties, 'LineStyle')))
    if ~any(strcmp(lineProperties, 'Marker'))
      lineProperties = [lineProperties, {'Marker', marker}];
    end
    lineProperties = [lineProperties, {'LineStyle', lineStyle}];
  end
  % XDataMode is 'auto' only when X is the auto sample index (single-argument
  % form); Y is always supplied, so YDataMode is 'manual'.
  if xAuto
    xMode = 'auto';
  else
    xMode = 'manual';
  end
  h = nelson.graphics.internal.stair('Parent', parent, 'XData', x, 'YData', y, 'Color', color, ...
    'XDataMode', xMode, 'YDataMode', 'manual', 'Visible', 'off', lineProperties{:});
end
%=============================================================================
