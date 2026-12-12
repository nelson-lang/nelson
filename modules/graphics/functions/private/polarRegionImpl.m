%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function h = polarRegionImpl(kind, args)
  % shared implementation of thetaregion ('theta'), radiusregion ('radius') and polarregion
  args = convertStringToCharArgs(args);
  [ax, args] = regionAxes(args);
  checkFirstBound(args);
  if strcmp(kind, 'polar')
    [thetaSpans, radiusSpans, shape, args] = polarSpans(args);
  else
    [spans, shape, args] = oneKindSpans(args);
    infinite = repmat([-Inf; Inf], 1, size(spans, 2));
    if strcmp(kind, 'theta')
      thetaSpans = spans;
      radiusSpans = infinite;
    else
      thetaSpans = infinite;
      radiusSpans = spans;
    end
  end
  if rem(numel(args), 2) ~= 0
    error('Nelson:graphics:invalidNameValueArguments', 'Invalid parameter/value pair arguments.');
  end
  count = size(thetaSpans, 2);
  h = gobjects(count, 1);
  for k = 1:count
    h(k) = nelson.graphics.internal.polarRegion('Parent', ax, ...
      'ThetaSpan', thetaSpans(:, k)', 'RadiusSpan', radiusSpans(:, k)', args{:});
  end
  h = reshape(h, shape);
  % the regions count with the data for the automatic radial limits; the grid is
  % drawn again only when those limits change
  state = polarGetState(ax, false);
  state.DataHandles = [state.DataHandles; h(:)];
  polarSetState(ax, state);
  polarRefresh(ax, state, true, true);
end
%=============================================================================
function [ax, args] = regionAxes(args)
  % the given axes, else the current one; a figure without axes gets a polar axes
  if ~isempty(args) && isscalar(args{1}) && isgraphics(args{1}) && ~isnumeric(args{1})
    ax = args{1};
    args(1) = [];
  else
    fig = groot().CurrentFigure;
    if isempty(fig) || isempty(fig.CurrentAxes)
      ax = polaraxes();
    else
      ax = fig.CurrentAxes;
    end
  end
  if ~isgraphics(ax, 'polaraxes')
    error('Nelson:graphics:polarRegionParent', 'Polar regions need a polar axes as parent.');
  end
end
%=============================================================================
function [spans, shape, args] = oneKindSpans(args)
  % two vectors (or a scalar and a vector) of bounds, or a 2-by-n or n-by-2 matrix
  if isempty(args) || ~isRegionBound(args{1})
    syntaxError();
  end
  first = double(args{1});
  if numel(args) >= 2 && isRegionBound(args{2})
    [spans, shape] = pairSpans(first, double(args{2}));
    args = args(3:end);
    return
  end
  spans = matrixSpans(first);
  if isempty(spans)
    syntaxError();
  end
  shape = [size(spans, 2), 1];
  args = args(2:end);
end
%=============================================================================
function [spans, shape] = pairSpans(first, second)
  % a scalar bound is shared by every region of the other vector
  shared = isscalar(first) ~= isscalar(second);
  if isscalar(first)
    first = repmat(first, size(second));
  elseif isscalar(second)
    second = repmat(second, size(first));
  end
  if ~isvector(first) || ~isequal(size(first), size(second))
    syntaxError();
  end
  spans = [first(:)'; second(:)'];
  shape = [numel(first), 1];
  if shared
    % a shared bound keeps the shape of the other vector
    shape = size(first);
  end
end
%=============================================================================
function [thetaSpans, radiusSpans, shape, args] = polarSpans(args)
  % one span per column of two 2-by-n matrices, or per row of two n-by-2 matrices
  if numel(args) < 2
    error('Nelson:graphics:notEnoughInputs', 'Not enough input arguments.');
  end
  if ~isRegionBound(args{1}) || ~isRegionBound(args{2})
    polarSyntaxError();
  end
  thetaSpans = matrixSpans(double(args{1}));
  radiusSpans = matrixSpans(double(args{2}));
  if isempty(thetaSpans) || ~isequal(size(thetaSpans), size(radiusSpans))
    polarSyntaxError();
  end
  if size(args{1}, 1) == 2
    shape = [1, size(thetaSpans, 2)];
  else
    shape = [size(thetaSpans, 2), 1];
  end
  args = args(3:end);
end
%=============================================================================
function spans = matrixSpans(values)
  spans = [];
  if isvector(values) && numel(values) == 2
    spans = values(:);
  elseif ismatrix(values) && size(values, 1) == 2
    spans = values;
  elseif ismatrix(values) && size(values, 2) == 2
    spans = values.';
  end
end
%=============================================================================
function tf = isRegionBound(value)
  tf = (isnumeric(value) || islogical(value)) && isreal(value) && ~isempty(value);
end
%=============================================================================
function checkFirstBound(args)
  % the first argument after the axes is always a bound
  if ~isempty(args) && ~isnumeric(args{1}) && ~islogical(args{1})
    error('Nelson:graphics:polarRegionNotNumeric', 'Region bounds must be numeric.');
  end
end
%=============================================================================
function syntaxError()
  error('Nelson:graphics:polarRegionSyntax', ...
    'Region bounds expected as two vectors of the same length, or as a 2-by-n or n-by-2 matrix.');
end
%=============================================================================
function polarSyntaxError()
  error('Nelson:graphics:polarRegionSpans', ...
    'Theta and radius spans expected as two n-by-2 (or 2-by-n) matrices of the same size.');
end
%=============================================================================
