%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = pie(varargin)
  nargoutchk(0, 1);
  [ax, X, labels, explode, normalize] = checkPieInputArguments(varargin);

  p = [];
  % cumulative fractions of the full turn
  if (normalize)
    turns = cumsum(X / sum(X));
  else
    turns = cumsum(X);
  end

  lengthX = length(X);
  setAxisCLim(ax, lengthX);
  for i = 1:lengthX
    p = [p, drawSliceOfPie(ax, turns, i, explode, labels)];
  end
  setAxisProperties(ax);
  setVisibility(p);
  if nargout == 1
    varargout{1} = p;
  else
    varargout = {};
  end
end
%=============================================================================
function setVisibility(p)
  if ~isempty(p)
    set(p, 'Visible', 'on');
  end
end
%=============================================================================
function setAxisCLim(ax, lengthX)
  if (lengthX == 1)
    ax.CLim = [1, 2];
  else
    ax.CLim = [1, lengthX];
  end
end
%=============================================================================
function [horizontal, vertical] = determineAlignment(xt, yt)
  % the label leans away from the pie: one choice per octant of its angle
  octant = mod(floor((mod(atan2d(yt, xt), 360) + 22.5) / 45), 8) + 1;
  horizontals = {'left', 'left', 'center', 'right', 'right', 'right', 'center', 'left'};
  verticals = {'middle', 'bottom', 'bottom', 'bottom', 'middle', 'top', 'top', 'top'};
  horizontal = horizontals{octant};
  vertical = verticals{octant};
end
%=============================================================================
function [XP, YP] = calculatePatchCoordinates(xoff, yoff, theta)
  % the center, then the arc: the center takes the sign of the arc ends, as in the reference
  radius = [0, ones(1, numel(theta)), 0];
  angles = [theta(1), theta, theta(end)];
  XP = radius .* cos(angles);
  YP = radius .* sin(angles);
  if (xoff ~= 0 || yoff ~= 0)
    XP = XP + xoff;
    YP = YP + yoff;
  end
end
%=============================================================================
function setAxisProperties(ax)
  axis(ax, 'off');
  ax.PlotBoxAspectRatio = [1, 1, 1];
  ax.DataAspectRatioMode = 'auto';
  axis(ax, [-1.2, 1.2, -1.2, 1.2]);
  ax.ZLim = [-1, 1];
  ax.ZTick = [-1, 0, 1];
end
%=============================================================================
function validateLabels(haveLabels)
  if haveLabels
    error('Nelson:pie:labelsValuesAlreadyDefined', 'labels values already defined.');
  end
end
%=============================================================================
function validateExplode(haveExplode)
  if haveExplode
    error('Nelson:pie:explodeValuesAlreadyDefined', 'explode values already defined.');
  end
end
%=============================================================================
function labels = createLabels(X, normalize)
  if (normalize)
    XL = round(100 * X ./ sum(X));
  else
    XL = round(100 * X);
  end

  for i = 1:length(X)
    labels{i} = sprintf('%d%%', XL(i));
  end
end
%=============================================================================
function validateSizes(X, labels, explode)
  if (numel(X) ~= numel(labels))
    error('Nelson:pie:sizeMismatchOfX', 'Size mismatch of X and %s on arguments.', 'labels');
  end
  if ~isequal(size(X), size(explode))
    error('Nelson:pie:sizeMismatchOfX', 'Size mismatch of X and %s on arguments.', 'explode');
  end
end
%=============================================================================
function [theta, middle] = sliceAngles(turns, i)
  % counterclockwise from the top, in even steps of at most 3.6 degrees
  if (i == 1)
    first = 0;
  else
    first = turns(i - 1);
  end
  last = turns(i);
  steps = max(1, ceil(360 * (last - first) / 3.6));
  theta = linspace(pi / 2 + 2 * pi * first, pi / 2 + 2 * pi * last, steps + 1);
  middle = (theta(1) + theta(end)) / 2;
end
%=============================================================================
function [xoff, yoff] = calculateOffset(explode, middle, i)
  if (explode(i))
    xoff = 0.1 * cos(middle);
    yoff = 0.1 * sin(middle);
  else
    xoff = 0;
    yoff = 0;
  end
end
%=============================================================================
function [xt, yt] = calculateTextPosition(xoff, yoff, middle)
  % the label moves with an exploded slice
  xt = xoff + 1.1 * cos(middle);
  yt = yoff + 1.1 * sin(middle);
end
%=============================================================================
function p = drawSliceOfPie(ax, turns, i, explode, labels)
  [theta, middle] = sliceAngles(turns, i);
  [xoff, yoff] = calculateOffset(explode, middle, i);
  [xt, yt] = calculateTextPosition(xoff, yoff, middle);
  [horizontal, vertical] = determineAlignment(xt, yt);
  [XP, YP] = calculatePatchCoordinates(xoff, yoff, theta);
  defaultColor = graphicsDefaultEdgeColor();
  p = [patch(ax, XP, YP, i, 'EdgeColor', defaultColor, 'Visible', 'off'), ...
    text(xt, yt, labels{i}, 'Parent', ax, 'Color', defaultColor, ...
    'HorizontalAlignment', horizontal, 'VerticalAlignment', vertical, 'Visible', 'off')];
end
%=============================================================================
function [ax, X, labels, explode, normalize] = checkPieInputArguments(inputArguments)
  nbInputArguments = length(inputArguments);
  if (nbInputArguments >= 2) && isscalar(inputArguments{1}) ...
    && (isgraphics(inputArguments{1}, 'axes') || isgraphics(inputArguments{1}, 'hggroup'))
    ax = newplotTarget(inputArguments{1}(1));
    inputArguments(1) = [];
    nbInputArguments = nbInputArguments - 1;
  else
    ax = newplotTarget(graphicsParentProperty(inputArguments));
  end
  if nbInputArguments < 1
    error('Nelson:notEnoughInputs', 'Not enough input arguments.');
  end
  if nbInputArguments > 3
    error('Nelson:tooManyInputs', 'Too many input arguments.');
  end
  haveExplode = false;
  haveLabels = false;

  X = inputArguments{1};
  X = X(:)';
  if (nbInputArguments > 1)
    arg = inputArguments{2};
    if iscell(arg)
      labels = arg;
      haveLabels = true;
    elseif (isnumeric(arg) || islogical(arg))
      explode = arg;
      haveExplode = true;
    else
      error('Nelson:pie:explodeOrLabelsExpected', 'explode or labels values expected.');
    end
  end
  if (nbInputArguments > 2)
    arg = inputArguments{3};
    if iscell(arg) || isstring(arg)
      validateLabels(haveLabels)
      labels = arg;
      haveLabels = true;
    elseif (isnumeric(arg) || islogical(arg))
      validateExplode(haveExplode)
      explode = arg;
      haveExplode = true;
    else
      error('Nelson:pie:explodeOrLabelsExpected', 'explode or labels values expected.');
    end
  end

  if (~haveExplode)
    explode = zeros(size(X));
  end

  normalize = true;
  if (sum(X(:)) < 1)
    normalize = false;
  end

  if (~haveLabels)
    labels = createLabels(X, normalize);
  end

  validateSizes(X, labels, explode);
end
%=============================================================================
