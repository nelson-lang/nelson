%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = plot3(varargin)
  inputArguments = convertStringToCharArgs(varargin);
  nbInputArguments = nargin;

  if (nbInputArguments >= 2) && isscalar(inputArguments{1}) && (isgraphics(inputArguments{1}, 'axes') ...
      || isgraphics(inputArguments{1}, 'hggroup') || isgraphics(inputArguments{1}, 'hgtransform'))
    target = inputArguments{1}(1);
    inputArguments(1) = [];
    nbInputArguments = nbInputArguments - 1;
  else
    target = graphicsParentProperty(inputArguments);
  end
  propertyIndex = 0;
  if (nbInputArguments > 2)
    propertyIndex = nbInputArguments - 1;
    bContinue = true;
    while ((propertyIndex >= 1) && bContinue)
      bContinue = isLineProperty(inputArguments{propertyIndex});
      if bContinue
        propertyIndex = propertyIndex - 2;
      end
    end
    propertyIndex = propertyIndex + 2;
  end
  propertiesList = {};

  if ((propertyIndex > 0) && (propertyIndex < nbInputArguments))
    propertiesList = inputArguments(propertyIndex:end);
    inputArguments(propertyIndex:end) = [];
  end

  graphicsCheckParentProperty(propertiesList);
  if (length(inputArguments) < 3)
    error('Nelson:notEnoughInputs', 'Not enough input arguments.');
  end
  % empty data draw nothing: no axes is created, reset or turned to 3-D
  if hasEmptyValue(inputArguments)
    inputArguments = removeEmptySeries(inputArguments);
    if isempty(inputArguments)
      if (nargout > 0)
        varargout{1} = nelson.graphics.internal.emptyGraphicsArray('line');
      end
      return
    end
  end

  go = newplotTarget(target);
  if isgraphics(go, 'hggroup') || isgraphics(go, 'hgtransform')
    ax = ancestor(go, 'axes');
  else
    ax = go;
  end
  h = plotSeries(inputArguments, go, propertiesList);
  if ~ishold(ax)
    view(ax, 3);
  end
  if isempty(find(strcmp(propertiesList, 'Visible')))
    h.Visible = 'on';
  end
  if (nargout > 0)
    varargout{1} = h;
  end
end
%=============================================================================
function h = plotSeries(inputArguments, go, propertiesList)
  % Draws each X, Y, Z series of the data arguments with its line specification.
  h = [];
  while (~isempty(inputArguments))
    cs = '';
    ms = '';
    ps = '';
    if (length(inputArguments) < 3)
      error('Nelson:notEnoughInputs', 'Not enough input arguments.');
    end
    r = true;
    if (length(inputArguments) > 3)
      [ps, cs, ms, msg] = colstyle(inputArguments{4}, '', false);
      r = isempty(msg);
    end
    if (length(inputArguments) == 3 || (length(inputArguments) > 3) && ~r)
      h = [h; plot_XYZ(inputArguments{1}, inputArguments{2}, inputArguments{3}, go, propertiesList)];
      inputArguments(1:3) = [];
    elseif ((length(inputArguments) >= 4) && r)
      h = [h; plot_XYZ(inputArguments{1}, inputArguments{2}, inputArguments{3}, go, completeProperties(cs, ms, ps, ...
        propertiesList))];
      inputArguments(1:4) = [];
    end
  end
end
%=============================================================================
function inputArguments = removeEmptySeries(inputArguments)
  % Drops the X, Y, Z series whose coordinates are all empty, with their line
  % specification. Each series holding an empty array is checked before anything is drawn.
  kept = {};
  while (~isempty(inputArguments))
    if (length(inputArguments) < 3)
      error('Nelson:notEnoughInputs', 'Not enough input arguments.');
    end
    nbUsed = 3;
    if (length(inputArguments) > 3)
      [~, ~, ~, msg] = colstyle(inputArguments{4}, '', false);
      if isempty(msg)
        nbUsed = 4;
      end
    end
    if ~lineDataIsEmpty(inputArguments(1:3))
      kept = [kept, inputArguments(1:nbUsed)];
    end
    inputArguments(1:nbUsed) = [];
  end
  inputArguments = kept;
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
function h = plot_XYZ(X, Y, Z, go, lineProperties)
  h = [];
  [XYZ, typedAxes] = typedAxisInputs(go, {X, Y, Z}, {'x', 'y', 'z'});
  [X, Y, Z] = XYZ{:};
  if ((isvector(X) || isvector(Y) || isvector(Z)) && (~isvector(X) || ~isvector(Y) || ~isvector(Z)))
    rows = max([size(X, 1), size(Y, 1), size(Z, 1)]);
    cols = max([size(X, 2), size(Y, 2), size(Z, 2)]);
    X = resizeMatrix(X, rows, cols);
    Y = resizeMatrix(Y, rows, cols);
    Z = resizeMatrix(Z, rows, cols);
  end
  if (isvector(X))
    X = X(:);
  end;
  if (isvector(Y))
    Y = Y(:);
  end;
  if (isvector(Z))
    Z = Z(:);
  end;
  for i = 1:size(Z, 2)
    h = [h; plotVector(go, X(:, i), Y(:, i), Z(:, i), lineProperties)];
  end
  applyTypedAxes(go, typedAxes);
end
%=============================================================================
function x = resizeMatrix(a, rows, cols)
  if (length(a) == rows)
    x = repmat(a(:), [1, cols]);
  elseif (length(a) == cols)
    x = repmat(a(:)', [rows, 1]);
  else
    error('Nelson:plot3:invalidInputArguments', 'Wrong size for input arguments: vectors with same size expected.');
  end
end
%=============================================================================
function hl = plotVector(go, x, y, z, lineProperties)
  if isgraphics(go, 'hggroup') || isgraphics(go, 'hgtransform')
    ax = ancestor(go, 'axes');
  else
    ax = go;
  end
  [lineStyle, marker] = getLineStyleAndUpdateIndex(ax);
  color = getColorAndUpdateIndex(ax);
  if (~any(strcmp(lineProperties, 'LineStyle')))
    if ~any(strcmp(lineProperties, 'Marker'))
      lineProperties = [lineProperties, {'Marker', marker}];
    end
    lineProperties = [lineProperties, {'LineStyle', lineStyle}];
  end
  hl = nelson.graphics.internal.line('Parent', go, 'XData', x, 'YData', y, 'ZData', z, 'Color', color, 'Visible', ...
    'off', lineProperties{:});
end
%=============================================================================
