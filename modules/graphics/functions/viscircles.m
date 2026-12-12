%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = viscircles(varargin)
  % h = viscircles(centers, radii)
  % h = viscircles(ax, centers, radii)
  % h = viscircles(..., 'Color', c, 'LineWidth', w, 'LineStyle', s, 'EnhanceVisibility', tf)
  narginchk(2, inf);
  nargoutchk(0, 1);
  args = varargin;
  ax = [];
  if isscalar(args{1}) && isgraphics(args{1}, 'axes')
    ax = args{1};
    args(1) = [];
  end
  if numel(args) < 2
    error('Nelson:viscircles:notEnoughInputs', 'CENTERS and RADII are required.');
  end
  centers = args{1};
  radii = args{2};
  if ~isnumeric(centers) || size(centers, 2) ~= 2 || ndims(centers) > 2
    error('Nelson:viscircles:invalidCenters', 'CENTERS must be an N-by-2 matrix.');
  end
  numCircles = size(centers, 1);
  radii = radii(:);
  if ~isnumeric(radii) || any(radii < 0)
    error('Nelson:viscircles:negativeRadii', 'RADII must be nonnegative numbers.');
  end
  if isscalar(radii)
    radii = repmat(radii, numCircles, 1);
  elseif numel(radii) ~= numCircles
    error('Nelson:viscircles:invalidRadii', ...
      'RADII must be a scalar or have one value per circle.');
  end
  color = [1 0 0];
  lineWidth = 2;
  lineStyle = '-';
  enhance = true;
  k = 3;
  while k <= numel(args)
    if k + 1 > numel(args)
      error('Nelson:viscircles:nameValuePairs', 'Name-value arguments must be paired.');
    end
    name = lower(char(args{k}));
    value = args{k + 1};
    switch name
      case 'color'
        color = value;
      case 'linewidth'
        lineWidth = value;
      case 'linestyle'
        lineStyle = value;
      case 'enhancevisibility'
        enhance = logical(value);
      otherwise
        error('Nelson:viscircles:unknownParameter', 'Unsupported "%s" option.', name);
    end
    k = k + 2;
  end
  if numCircles == 0
    if nargout > 0
      varargout{1} = [];
    end
    return;
  end
  if isempty(ax)
    ax = gca();
  end
  [x, y] = circlesOutline(double(centers), double(radii));
  group = hggroup('Parent', ax);
  % a white outline one point wider under the circles keeps them visible on any image
  if enhance
    line(x, y, 'Color', [1 1 1], 'LineWidth', lineWidth + 1, 'LineStyle', lineStyle, ...
      'Parent', group);
  end
  line(x, y, 'Color', color, 'LineWidth', lineWidth, 'LineStyle', lineStyle, 'Parent', group);
  if nargout > 0
    varargout{1} = group;
  end
end
%=============================================================================
function [x, y] = circlesOutline(centers, radii)
  % every circle on 181 points two degrees apart, followed by NaN
  theta = [(0:2:360) * pi / 180, NaN];
  x = reshape((centers(:, 1) + radii * cos(theta)).', 1, []);
  y = reshape((centers(:, 2) + radii * sin(theta)).', 1, []);
end
