%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = plot(varargin)
  inputArguments = convertStringToCharArgs(varargin);
  nbInputArguments = nargin;
  go = [];
  if (nbInputArguments >= 2) && (isscalar(inputArguments{1}) && (isgraphics(inputArguments{1}, 'axes') || isgraphics(inputArguments{1}, 'hggroup') || isgraphics(inputArguments{1}, 'hgtransform')))
    go = inputArguments{1}(1);
    inputArguments(1) = [];
    nbInputArguments = nbInputArguments - 1;
  end
  % plot(ax, G, ...): a graph or digraph object draws itself
  if ~isempty(go) && (nbInputArguments >= 1) && (isa(inputArguments{1}, 'graph') || isa(inputArguments{1}, 'digraph'))
    h = plot(inputArguments{1}, go, inputArguments{2:end});
    if nargout > 0
      varargout{1} = h;
    end
    return
  end

  propertyIndex = 0;
  if (nbInputArguments > 2)
    propertyIndex = nbInputArguments - 1;
    bContinue = 1;
    while ((propertyIndex >= 1) && bContinue)
      bContinue = isLineProperty(inputArguments{propertyIndex});
      if bContinue
        propertyIndex = propertyIndex - 2;
      end
    end
    propertyIndex = propertyIndex + 2;
  end

  propertiesList = {};
  if ((propertyIndex > 0) & (propertyIndex < nbInputArguments))
    propertiesList = inputArguments(propertyIndex:end);
    inputArguments(propertyIndex:end) = [];
  end
  [go, propertiesList] = extractParentProperty(go, propertiesList);

  if ~isempty(go) && ~isgraphics(go, 'axes') && ~isgraphics(go, 'hggroup') && ~isgraphics(go, 'hgtransform')
    error('Nelson:graphics:invalidParentType', 'Parent must be an axes, hggroup or hgtransform object.');
  end
  if isempty(inputArguments)
    error('Nelson:notEnoughInputs', 'Not enough input arguments.');
  end
  % empty data draw nothing: no axes is created or reset
  if hasEmptyValue(inputArguments)
    inputArguments = removeEmptySeries(inputArguments);
    if isempty(inputArguments)
      if (nargout > 0)
        varargout{1} = nelson.graphics.internal.emptyGraphicsArray('line');
      end
      return
    end
  end

  setBox = newplotResetsAxes(go);
  if isempty(go)
    go = newplot();
  elseif isgraphics(go, 'axes')
    go = newplot(go);
  end
  if isgraphics(go, 'hggroup') || isgraphics(go, 'hgtransform')
    ax = ancestor(go, 'axes');
  else
    ax = go;
  end
  if setBox && ~isUiFigureAxes(ax)
    ax.Box = 'on';
  end

  h = plotSeries(inputArguments, go, propertiesList);
  if isempty(find(strcmp(propertiesList, 'Visible')))
    h.Visible = 'on';
  end
  if (nargout > 0)
    varargout{1} = h;
  end
end
%=============================================================================
function h = plotSeries(inputArguments, go, propertiesList)
  % Draws each series of the data arguments with its line specification.
  h = [];
  while (~isempty(inputArguments))
    if (length(inputArguments) == 1)
      if isempty(h)
        h = plot_Y(inputArguments{1}, go, propertiesList);
      else
        h = [h; plot_Y(inputArguments{1}, go, propertiesList)];
      end
      inputArguments(1) = [];
    else
      [ps, cs, ms, msg] = colstyle(inputArguments{2}, 'plot', false);
      r = isempty(msg);
      if (r)
        h = [h; plot_Y(inputArguments{1}, go, completeProperties(cs, ms, ps, propertiesList))];
        inputArguments(1:2) = [];
      elseif (length(inputArguments) == 2)
        if isempty(h)
          h = plot_XY(inputArguments{1}, inputArguments{2}, go, propertiesList);
        else
          h = [h; plot_XY(inputArguments{1}, inputArguments{2}, go, propertiesList)];
        end
        inputArguments(1:2) = [];
      else
        [ps, cs, ms, msg] = colstyle(inputArguments{3}, 'plot', false);
        r = isempty(msg);
        if (r)
          h = [h; plot_XY(inputArguments{1}, inputArguments{2}, go, completeProperties(cs, ms, ps, propertiesList))];
          inputArguments(1:3) = [];
        else
          if (isempty(h))
            h = plot_XY(inputArguments{1}, inputArguments{2}, go, propertiesList);
          else
            h = [h; plot_XY(inputArguments{1}, inputArguments{2}, go, propertiesList)];
          end
          inputArguments(1:2) = [];
        end
      end
    end
  end
end
%=============================================================================
function inputArguments = removeEmptySeries(inputArguments)
  % Drops the series whose coordinates are all empty, with their line specification.
  % Each series holding an empty array is checked before anything is drawn.
  kept = {};
  while (~isempty(inputArguments))
    nbData = 1;
    nbUsed = 1;
    if (length(inputArguments) > 1)
      if isLineSpec(inputArguments{2})
        nbUsed = 2;
      else
        nbData = 2;
        nbUsed = 2;
        if (length(inputArguments) > 2) && isLineSpec(inputArguments{3})
          nbUsed = 3;
        end
      end
    end
    if ~lineDataIsEmpty(inputArguments(1:nbData))
      kept = [kept, inputArguments(1:nbUsed)];
    end
    inputArguments(1:nbUsed) = [];
  end
  inputArguments = kept;
end
%=============================================================================
function tf = isLineSpec(value)
  [~, ~, ~, msg] = colstyle(value, 'plot', false);
  tf = isempty(msg);
end
%=============================================================================
function tf = isUiFigureAxes(ax)
  tf = false;
  if ~isgraphics(ax, 'axes')
    return
  end
  parent = ax.Parent;
  if isempty(parent) || ~isgraphics(parent, 'figure')
    return
  end
  requiredProperties = {'MenuBar', 'ToolBar', 'NumberTitle', 'IntegerHandle'};
  for k = 1:numel(requiredProperties)
    if ~isprop(parent, requiredProperties{k})
      return
    end
  end
  tf = strcmp(parent.MenuBar, 'none') && strcmp(parent.ToolBar, 'none') ...
    && strcmp(parent.NumberTitle, 'off') && strcmp(parent.IntegerHandle, 'off');
end
%=============================================================================
function [parent, propertiesList] = extractParentProperty(parent, propertiesList)
  parentIndex = [];
  for k = 1:2:(length(propertiesList) - 1)
    if ischar(propertiesList{k}) && strcmpi(propertiesList{k}, 'Parent')
      parentIndex = k;
    end
  end
  if ~isempty(parentIndex)
    parent = propertiesList{parentIndex + 1};
    propertiesList(parentIndex:parentIndex + 1) = [];
  end
end
%=============================================================================
function q = completeProperties(cs, ms, ps, p)
  if isempty(ps)
    ps = 'none';
  end
  % a line specification without a marker draws none
  if isempty(ms)
    ms = 'none';
  end
  if (strcmp(cs, ''))
    q = {'Marker', ms, 'LineStyle', ps, p{:}};
  else
    q = {'Color', cs, 'Marker', ms, 'LineStyle', ps, p{:}};
  end
end
%=============================================================================
function k = plotVector(go, x, y, lineProperties)
  if isgraphics(go, 'hggroup') || isgraphics(go, 'hgtransform')
    ax = ancestor(go, 'axes');
  else
    ax = go;
  end
  [lineStyle, marker] = getLineStyleAndUpdateIndex(ax);
  % the line takes the series index reserved with its color
  color = getColorAndUpdateIndex(ax);
  autoProperties = {'Color', color};
  if ~hasLineProperty(lineProperties, 'Color')
    autoProperties = [autoProperties, {'ColorMode', 'auto'}];
  end
  if ~hasLineProperty(lineProperties, 'LineStyle')
    autoProperties = [autoProperties, {'LineStyle', lineStyle, 'LineStyleMode', 'auto'}];
    if ~hasLineProperty(lineProperties, 'Marker')
      autoProperties = [autoProperties, {'Marker', marker, 'MarkerMode', 'auto'}];
    end
  end
  k = nelson.graphics.internal.line('Parent', go, 'XData', x, 'YData', y, autoProperties{:}, 'Visible', 'off', ...
    lineProperties{:});
end
%=============================================================================
function tf = hasLineProperty(lineProperties, name)
  tf = false;
  for k = 1:2:numel(lineProperties)
    if ischar(lineProperties{k}) && strcmpi(lineProperties{k}, name)
      tf = true;
      return
    end
  end
end
%=============================================================================
function h = plot_XY(X, Y, go, lineProperties)
  h = [];
  [X, xCategories] = categoricalAxisCodes(go, X, 'x');
  [Y, yCategories] = categoricalAxisCodes(go, Y, 'y');
  [X, xIsDate, xDurationFormat, xDateFormat] = datetimeToSerial(X);
  [Y, yIsDate, yDurationFormat, yDateFormat] = datetimeToSerial(Y);
  [X, Y] = matchMatrix(X, Y);
  if (isvector(X))
    X = X(:);
  end;
  if (isvector(Y))
    Y = Y(:);
  end;
  for i = 1:size(Y, 2)
    h = [h; plotVector(go, X(:, i), Y(:, i), lineProperties)];
  end
  if xIsDate || yIsDate
    showLinesBeforeDatetimeTicks(h, lineProperties);
  end
  if xIsDate
    applyDatetimeAxis(go, 'x', xDurationFormat, xDateFormat);
  end
  if yIsDate
    applyDatetimeAxis(go, 'y', yDurationFormat, yDateFormat);
  end
  applyCategoricalAxes(go, xCategories, yCategories);
end
%=============================================================================
function applyCategoricalAxes(go, xCategories, yCategories)
  if isempty(xCategories) && isempty(yCategories)
    return
  end
  ax = go;
  if ~isgraphics(ax, 'axes')
    ax = ancestor(go, 'axes');
  end
  if ~isempty(xCategories)
    nelson.graphics.internal.axisCategorical(ax, 'x', xCategories);
  end
  if ~isempty(yCategories)
    nelson.graphics.internal.axisCategorical(ax, 'y', yCategories);
  end
end
%=============================================================================
% Invisible lines are left out of the automatic limits, so show them before the date ticks are read.
function showLinesBeforeDatetimeTicks(h, lineProperties)
  if ~isempty(h) && isempty(find(strcmp(lineProperties, 'Visible'), 1))
    set(h, 'Visible', 'on');
  end
end
%=============================================================================
function [a, b] = matchMatrix(a, b)
  if (isvector(a) && ~isvector(b))
    if (length(a) == size(b, 1))
      a = repmat(a(:), [1, size(b, 2)]);
      return
    else
      if (length(a) == size(b, 2))
        b = b';
        a = repmat(a(:)', [size(b, 2), 1])';
        return
      else
        error('Nelson:dimagree:dimensionsDoNotMatch', 'Dimensions do not match.');
      end
    end
  end
  if (~isvector(a) && isvector(b))
    if (length(b) == size(a, 1))
      b = repmat(b(:), [1, size(a, 2)]);
    else
      if (length(b) == size(a, 2))
        a = a';
        b = repmat(b(:)', [size(a, 2), 1])';
      else
        error('Nelson:dimagree:dimensionsDoNotMatch', 'Dimensions do not match.');
      end
    end
  end
end
%=============================================================================
function h = plot_Y(Y, go, lineProperties)
  h = [];
  [Y, yCategories] = categoricalAxisCodes(go, Y, 'y');
  [Y, yIsDate, yDurationFormat, yDateFormat] = datetimeToSerial(Y);
  if (isvector(Y)) Y = Y(:); end;
  if (isreal(Y))
    n = 1:size(Y, 1);
    lineProperties = [lineProperties, {'XDataMode', 'auto'}];
    for i = 1:size(Y, 2)
      h = [h; plotVector(go, n, Y(:, i), lineProperties)];
    end
  else
    for i = 1:size(Y, 2)
      h = [h; plotVector(go, real(Y(:, i)), imag(Y(:, i)), lineProperties)];
    end
  end
  if yIsDate
    showLinesBeforeDatetimeTicks(h, lineProperties);
    applyDatetimeAxis(go, 'y', yDurationFormat, yDateFormat);
  end
  applyCategoricalAxes(go, {}, yCategories);
end
%=============================================================================
