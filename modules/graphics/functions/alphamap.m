%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = alphamap(varargin)
  narginchk(0, 3);
  args = convertStringToCharArgs(varargin);
  target = [];
  if ~isempty(args) && ~ischar(args{1}) && isscalar(args{1}) && isgraphics(args{1})
    target = args{1};
    args(1) = [];
    if ~(isgraphics(target, 'figure') || alphamapIsAxes(target))
      error('Nelson:alphamap:invalidTarget', 'Target must be a figure or an axes.');
    end
  end
  if isempty(target)
    target = gcf();
  end
  current = target.Alphamap;
  if isempty(args)
    nargoutchk(0, 1);
    varargout{1} = current;
    return
  end
  value = args{1};
  if ischar(value)
    if numel(args) > 1
      parameter = args{2};
      if ~(isnumeric(parameter) && isscalar(parameter) && isreal(parameter))
        error('Nelson:alphamap:invalidParameter', 'Second argument must be a real numeric scalar.');
      end
    else
      parameter = [];
    end
    map = alphamapFromName(value, current, parameter);
    if nargout > 0
      varargout{1} = map;
      return
    end
  else
    if numel(args) > 1
      error('Nelson:graphics:invalidInputArguments', 'Invalid input arguments.');
    end
    map = value;
    if ~(isnumeric(map) || islogical(map)) || ndims(map) ~= 2 || ~any(size(map) == 1)
      error('Nelson:alphamap:invalidMap', 'Alphamap must be a numeric vector.');
    end
  end
  alphamapApply(target, map);
  if nargout > 0
    varargout{1} = target.Alphamap;
  end
end
%=============================================================================
function tf = alphamapIsAxes(h)
  tf = isgraphics(h, 'axes') || isgraphics(h, 'polaraxes');
end
%=============================================================================
function alphamapApply(target, map)
  % a figure passes its map to each of its axes
  target.Alphamap = map;
  if isgraphics(target, 'figure')
    axesList = [findobj(target, 'Type', 'axes'); findobj(target, 'Type', 'polaraxes')];
    for k = 1:numel(axesList)
      axesList(k).Alphamap = map;
    end
  end
end
%=============================================================================
function map = alphamapFromName(name, current, parameter)
  n = numel(current);
  if ~isempty(parameter) && any(strcmp(name, {'rampup', 'rampdown', 'vup', 'vdown'}))
    n = max(floor(parameter), 0);
  end
  switch name
    case 'default'
      map = get(groot, 'DefaultFigureAlphamap');
    case 'rampup'
      map = linspace(0, 1, n);
    case 'rampdown'
      map = linspace(1, 0, n);
    case 'vup'
      map = [linspace(0, 1, ceil(n / 2)), linspace(1, 0, floor(n / 2))];
    case 'vdown'
      map = 1 - [linspace(0, 1, ceil(n / 2)), linspace(1, 0, floor(n / 2))];
    case {'increase', 'decrease'}
      delta = 0.1;
      if ~isempty(parameter)
        delta = parameter;
      end
      if strcmp(name, 'decrease')
        delta = -delta;
      end
      map = min(max(double(current) + delta, 0), 1);
    case 'spin'
      shift = 1;
      if ~isempty(parameter)
        shift = round(parameter);
      end
      map = current;
      if n > 0
        k = mod(shift, n);
        map = current([k + 1:n, 1:k]);
      end
    otherwise
      error('Nelson:alphamap:unknownName', 'Unknown alphamap name: ''%s''.', name);
  end
end
%=============================================================================
