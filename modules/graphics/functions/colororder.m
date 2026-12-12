%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = colororder(varargin)
  narginchk(0, 2);
  nargoutchk(0, 1);
  args = convertStringToCharArgs(varargin);
  [ax, args] = parseAxis(args);
  if isempty(args)
    varargout{1} = ax.ColorOrder;
    return
  end
  colors = colorOrderValue(args{1});
  ax.ColorOrder = colors;
  nelson.graphics.internal.seriesCycle(ax, 1);
  updateAutomaticBarColors(ax, colors);
  if nargout == 1
    error('Nelson:graphics:invalidOutputArgument', 'Invalid output argument.');
  end
end
%=============================================================================
function [ax, args] = parseAxis(args)
  if ~isempty(args) && isscalar(args{1}) && isgraphics(args{1}, 'axes')
    ax = args{1};
    args = args(2:end);
  else
    ax = gca();
  end
end
%=============================================================================
function colors = colorOrderValue(value)
  if ischar(value) || isStringScalar(value)
    colors = namedColorOrder(char(value));
  elseif isnumeric(value) && isreal(value) && size(value, 2) == 3
    colors = double(value);
  else
    error('Nelson:graphics:invalidInputArguments', 'Invalid input arguments.');
  end
end
%=============================================================================
function colors = namedColorOrder(name)
  % the named palettes are those of orderedcolors; 'default' is 'gem'
  names = {'default', 'gem', 'gem12', 'glow', 'glow12', 'sail', 'reef', 'meadow', 'dye', 'earth'};
  if ~any(strcmpi(name, names))
    error('Nelson:colororder:unknownColorOrder', 'Unknown color order.');
  end
  if strcmpi(name, 'default')
    name = 'gem';
  end
  colors = orderedcolors(name);
end
%=============================================================================
function updateAutomaticBarColors(ax, colors)
  bars = findobj(ax, 'Type', 'bar');
  for k = 1:numel(bars)
    if strcmp(bars(k).FaceColorMode, 'auto')
      index = bars(k).SeriesIndex;
      if isnumeric(index) && isscalar(index)
        row = mod(double(index) - 1, size(colors, 1)) + 1;
        bars(k).FaceColor = colors(row, :);
        bars(k).FaceColorMode = 'auto';
      end
    end
  end
end
%=============================================================================
