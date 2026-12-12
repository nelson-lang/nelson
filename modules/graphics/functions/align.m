%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = align(varargin)
  % align(h, horizontal, vertical), align(h, 'Fixed', distance, vertical),
  % align(h, horizontal, 'Fixed', distance), positions = align(...),
  % positions = align(positions, ...)
  nargoutchk(0, 1);
  if nargin < 3 || nargin > 5
    error('Nelson:align:wrongNumberInputs', 'Wrong number of input arguments.');
  end
  target = varargin{1};
  [horizontal, hDistance, vertical, vDistance] = alignArguments(varargin(2:end));
  isMatrix = isnumeric(target);
  if isMatrix
    if size(target, 2) ~= 4
      error('Nelson:align:invalidPositions', 'Positions must be a matrix of four columns.');
    end
    positions = double(target);
  else
    target = target(:)';
    if isempty(target) || ~all(isgraphics(target))
      error('Nelson:align:invalidHandles', 'Valid graphics objects expected.');
    end
    positions = pixelPositions(target);
  end
  positions = alignAlong(positions, 1, horizontal, hDistance);
  positions = alignAlong(positions, 2, vertical, vDistance);
  if nargout > 0
    varargout{1} = positions;
  elseif ~isMatrix
    applyPixelPositions(target, positions);
  end
end
%=============================================================================
function [horizontal, hDistance, vertical, vDistance] = alignArguments(args)
  [horizontal, hDistance, args] = alignOption(args, {'left', 'center', 'right', 'distribute', 'fixed', 'none'});
  [vertical, vDistance, args] = alignOption(args, {'top', 'middle', 'bottom', 'distribute', 'fixed', 'none'});
  if ~isempty(args)
    error('Nelson:align:wrongNumberInputs', 'Wrong number of input arguments.');
  end
end
%=============================================================================
function [option, distance, args] = alignOption(args, valid)
  distance = [];
  if isempty(args) || ~(ischar(args{1}) || (isstring(args{1}) && isscalar(args{1})))
    error('Nelson:align:wrongNumberInputs', 'Wrong number of input arguments.');
  end
  option = lower(char(args{1}));
  if ~any(strcmp(option, valid))
    error('Nelson:align:invalidOption', 'Invalid alignment option: %s.', char(args{1}));
  end
  args(1) = [];
  if strcmp(option, 'fixed')
    if isempty(args) || ~(isnumeric(args{1}) && isscalar(args{1}) && isreal(args{1}))
      error('Nelson:align:invalidDistance', 'A fixed alignment needs a distance in points.');
    end
    % the distance is given in points
    distance = double(args{1}) * 4 / 3;
    args(1) = [];
  end
end
%=============================================================================
function positions = alignAlong(positions, dim, option, distance)
  % dim 1 works on x and width, dim 2 on y and height
  low = positions(:, dim);
  span = positions(:, dim + 2);
  switch option
    case {'left', 'bottom'}
      low(:) = min(low);
    case {'right', 'top'}
      low = max(low + span) - span;
    case {'center', 'middle'}
      low = (min(low) + max(low + span)) / 2 - span / 2;
    case 'distribute'
      low = distributed(low, span);
    case 'fixed'
      low = fixedSpacing(low, span, distance);
  end
  positions(:, dim) = low;
end
%=============================================================================
function low = distributed(low, span)
  % the first and last objects stay; the gaps between the others become equal
  n = numel(low);
  if n < 3
    return
  end
  [~, order] = sort(low);
  first = low(order(1));
  last = low(order(end)) + span(order(end));
  gap = (last - first - sum(span)) / (n - 1);
  edge = first;
  for k = order(:)'
    low(k) = edge;
    edge = edge + span(k) + gap;
  end
end
%=============================================================================
function low = fixedSpacing(low, span, distance)
  % from the first object, each next one at the given distance
  [~, order] = sort(low);
  edge = low(order(1));
  for k = order(:)'
    low(k) = edge;
    edge = edge + span(k) + distance;
  end
end
%=============================================================================
function positions = pixelPositions(handles)
  positions = zeros(numel(handles), 4);
  for k = 1:numel(handles)
    units = handles(k).Units;
    handles(k).Units = 'pixels';
    positions(k, :) = handles(k).Position;
    handles(k).Units = units;
  end
end
%=============================================================================
function applyPixelPositions(handles, positions)
  for k = 1:numel(handles)
    units = handles(k).Units;
    set(handles(k), 'Units', 'pixels', 'Position', positions(k, :));
    handles(k).Units = units;
  end
end
%=============================================================================
