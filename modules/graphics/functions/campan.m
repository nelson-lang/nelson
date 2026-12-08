%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function campan(varargin)
  % campan(dtheta, dphi), campan(ax, dtheta, dphi)
  % campan(..., coordsys) with coordsys 'data' (default) or 'camera'.
  % campan(..., 'data', direction) with direction 'x', 'y', 'z' (default) or [x y z].
  % Turns the camera target around the camera position, in aspect-scaled units:
  % dtheta turns about the direction ('data') or the camera up vector ('camera'),
  % then dphi turns about the camera right axis. Both angles are in degrees.
  % The camera target and up vector become manual.
  narginchk(2, 5);
  nargoutchk(0, 0);
  [ax, args] = camAxesArgs(varargin);
  if (numel(args) < 2 || numel(args) > 4)
    error('Nelson:campan:anglesExpected', 'Horizontal and vertical angles expected.');
  end
  dtheta = args{1};
  dphi = args{2};
  if (~(isnumeric(dtheta) && isscalar(dtheta) && isreal(dtheta) && isfinite(dtheta)) ...
      || ~(isnumeric(dphi) && isscalar(dphi) && isreal(dphi) && isfinite(dphi)))
    error('Nelson:graphics:invalidCamAngle', 'Rotation angles must be real scalars.');
  end
  coordsys = 'data';
  if (numel(args) >= 3)
    coordsys = lower(char(args{3}));
    if (~any(strcmp(coordsys, {'data', 'camera'})))
      error('Nelson:campan:invalidCoordSys', 'Coordinate system must be ''data'' or ''camera''.');
    end
  end
  direction = [0, 0, 1];
  if (numel(args) >= 4)
    direction = camDirection(args{4});
  end
  [aspect, pos, ~, offset, up] = camScaledFrame(ax);
  forward = -offset;
  if (strcmp(coordsys, 'camera'))
    turnAxis = camOrthoUnit(up, forward);
  else
    turnAxis = direction ./ aspect;
  end
  forward = camRotateVector(forward, turnAxis, -dtheta);
  up = camRotateVector(up, turnAxis, -dtheta);
  right = cross(forward, up);
  forward = camRotateVector(forward, right, dphi);
  up = camRotateVector(up, right, dphi);
  set(ax, 'CameraTarget', pos + forward .* aspect, ...
    'CameraUpVector', camOrthoUnit(up, forward) .* aspect);
end
%=============================================================================
