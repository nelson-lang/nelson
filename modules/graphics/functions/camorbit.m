%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function camorbit(varargin)
  % camorbit(dtheta, dphi), camorbit(ax, dtheta, dphi)
  % camorbit(..., coordsys) with coordsys 'data' (default) or 'camera'.
  % camorbit(..., 'data', direction) with direction 'x', 'y', 'z' (default) or [x y z].
  % Orbits the camera position around the camera target, in aspect-scaled units:
  % dtheta turns about the direction ('data') or the camera up vector ('camera'),
  % then dphi turns about the camera right axis. Both angles are in degrees.
  % The camera position and up vector become manual.
  narginchk(2, 5);
  nargoutchk(0, 0);
  [ax, args] = camAxesArgs(varargin);
  if (numel(args) < 2 || numel(args) > 4)
    error('Nelson:camorbit:anglesExpected', 'Horizontal and vertical angles expected.');
  end
  dtheta = args{1};
  dphi = args{2};
  if (~isCamAngle(dtheta) || ~isCamAngle(dphi))
    error('Nelson:graphics:invalidCamAngle', 'Rotation angles must be real scalars.');
  end
  coordsys = 'data';
  if (numel(args) >= 3)
    coordsys = camOption(args{3}, {'data', 'camera'});
  end
  direction = [0, 0, 1];
  if (numel(args) >= 4)
    direction = camDirection(args{4});
  end
  [aspect, ~, tgt, offset, up] = camScaledFrame(ax);
  if (strcmp(coordsys, 'camera'))
    turnAxis = camOrthoUnit(up, offset);
  else
    turnAxis = direction ./ aspect;
  end
  offset = camRotateVector(offset, turnAxis, dtheta);
  up = camRotateVector(up, turnAxis, dtheta);
  right = cross(-offset, up);
  offset = camRotateVector(offset, right, -dphi);
  up = camRotateVector(up, right, -dphi);
  set(ax, 'CameraPosition', tgt + offset .* aspect, ...
    'CameraUpVector', camOrthoUnit(up, offset) .* aspect);
end
%=============================================================================
function tf = isCamAngle(v)
  tf = isnumeric(v) && isscalar(v) && isreal(v) && isfinite(v);
end
%=============================================================================
function value = camOption(v, allowed)
  if (~(ischar(v) || isStringScalar(v)) || ~any(strcmpi(char(v), allowed)))
    error('Nelson:camorbit:invalidCoordSys', 'Coordinate system must be ''data'' or ''camera''.');
  end
  value = lower(char(v));
end
%=============================================================================
