%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = lightangle(varargin)
  % h = lightangle(az, el), lightangle(ax, az, el), lightangle(h, az, el)
  % [az, el] = lightangle(h)
  inputArguments = convertStringToCharArgs(varargin);
  if (numel(inputArguments) == 1 && isscalar(inputArguments{1}) && isgraphics(inputArguments{1}, 'light'))
    nargoutchk(0, 2);
    h = inputArguments{1};
    [az, el] = positionToAngle(ancestor(h, 'axes'), double(h.Position));
    if nargout < 2
      varargout{1} = [az, el];
    else
      varargout{1} = az;
      varargout{2} = el;
    end
    return
  end
  nargoutchk(0, 1);
  [ax, h, az, el] = parseLightAngleInputs(inputArguments);
  pos = angleToPosition(ax, az, el);
  if isempty(h)
    h = light(ax, 'Position', pos, 'Style', 'infinite');
  else
    set(h, 'Position', pos);
  end
  if nargout > 0
    varargout{1} = h;
  end
end
%=============================================================================
function [ax, h, az, el] = parseLightAngleInputs(args)
  ax = gca();
  h = [];
  if ~isempty(args) && isscalar(args{1}) && isgraphics(args{1}, 'axes')
    ax = args{1};
    args = args(2:end);
  elseif ~isempty(args) && isscalar(args{1}) && isgraphics(args{1}, 'light')
    h = args{1};
    ax = ancestor(h, 'axes');
    args = args(2:end);
  end
  if length(args) ~= 2 || ~isnumeric(args{1}) || ~isscalar(args{1}) ...
      || ~isnumeric(args{2}) || ~isscalar(args{2})
    error('Nelson:lightangle:azimuthAndElevationExpected', 'Azimuth and elevation expected.');
  end
  az = double(args{1});
  el = double(args{2});
end
%=============================================================================
function scale = lightScale(ax)
  % The direction is stretched by DataAspectRatio, then by hypot(1/dx, 1/dz).
  aspect = double(ax.DataAspectRatio);
  if numel(aspect) ~= 3 || any(~isfinite(aspect)) || any(aspect <= 0)
    aspect = [1 1 1];
  end
  scale = aspect * hypot(1 / aspect(1), 1 / aspect(3));
end
%=============================================================================
function pos = angleToPosition(ax, az, el)
  c = cosd(el);
  if c == 0
    % the reference takes the sine of the raw value when the cosine is exactly zero
    z = sin(el);
  else
    z = sind(el);
  end
  pos = [c * sind(az), -c * cosd(az), z] .* lightScale(ax);
end
%=============================================================================
function [az, el] = positionToAngle(ax, pos)
  d = pos ./ lightScale(ax);
  az = atan2(d(2), d(1)) * 180 / pi + 90;
  el = atan2(d(3), hypot(d(1), d(2))) * 180 / pi;
end
%=============================================================================
