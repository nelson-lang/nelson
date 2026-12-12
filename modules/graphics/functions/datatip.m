%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = datatip(varargin)
  % datatip(target), datatip(target, x, y), datatip(target, x, y, z),
  % datatip(target, 'DataIndex', n), datatip(..., Name, Value), dt = datatip(...)
  narginchk(1, Inf);
  nargoutchk(0, 1);
  target = varargin{1};
  if ~isscalar(target) || ~isgraphics(target) || ~takesDataTips(target)
    error(_('Target must be a chart object that supports data tips.'));
  end
  [coordinates, options] = splitArguments(varargin(2:end));
  typed = checkCoordinates(coordinates);
  position = datatipPosition(target, coordinates);
  if typed
    % dates, durations and categories are read by the ruler of their axis
    dt = nelson.graphics.internal.datatip('Parent', target, options{:});
    set(dt, position{:});
  else
    dt = nelson.graphics.internal.datatip('Parent', target, position{:}, options{:});
  end
  % the UpdateFcn of the data cursor mode writes the text of the tip
  nelson.graphics.internal.applyDataTipUpdateFcn(ancestor(target, 'figure'), dt);
  if nargout > 0
    varargout{1} = dt;
  end
end
%=============================================================================
function tf = takesDataTips(target)
  % an image, and a line or a surface made by line() or surface(), take data tips with
  % fixed rows, without a template
  tf = isprop(target, 'DataTipTemplate') || any(strcmp(get(target, 'Type'), {'image', 'line', 'surface'}));
end
%=============================================================================
function [coordinates, options] = splitArguments(args)
  nPositional = 0;
  while nPositional < numel(args) && ~ischar(args{nPositional + 1}) && ~isstring(args{nPositional + 1})
    nPositional = nPositional + 1;
  end
  coordinates = args(1:nPositional);
  options = args(nPositional + 1:end);
  if mod(numel(options), 2) ~= 0
    error(_('Name-value arguments must come in pairs.'));
  end
end
%=============================================================================
function typed = checkCoordinates(coordinates)
  typed = false;
  for k = 1:numel(coordinates)
    value = coordinates{k};
    isTyped = isdatetime(value) || isduration(value) || iscategorical(value);
    isReal = isnumeric(value) && isreal(value);
    if ~isscalar(value) || ~(isReal || isTyped)
      error(_('Data tip coordinates must be real scalars.'));
    end
    typed = typed || isTyped;
  end
end
%=============================================================================
function position = datatipPosition(target, coordinates)
  position = {};
  if isempty(coordinates)
    return;
  end
  polar = strcmp(get(ancestor(target, {'axes', 'polaraxes'}), 'Type'), 'polaraxes');
  threeD = ~polar && isprop(target, 'ZData') && ~isempty(get(target, 'ZData'));
  switch numel(coordinates)
    case 2
      if threeD
        error(_('A data tip on a chart in three dimensions needs x, y and z coordinates.'));
      end
      position = {'X', coordinates{1}, 'Y', coordinates{2}};
      if polar
        % theta in radians, as the data of the chart
        position = {'Theta', double(coordinates{1}) * 180 / pi, 'R', double(coordinates{2})};
      end
    case 3
      if ~threeD
        error(_('A data tip on a chart in two dimensions needs x and y coordinates.'));
      end
      position = {'X', coordinates{1}, 'Y', coordinates{2}, 'Z', coordinates{3}};
    otherwise
      error(_('Give the data tip position as x and y, or x, y and z coordinates.'));
  end
end
%=============================================================================
