%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function camdolly(varargin)
  % camdolly(dx, dy, dz), camdolly(ax, dx, dy, dz)
  % camdolly(..., targetmode) targetmode 'movetarget' (default) or 'fixtarget'.
  % camdolly(..., targetmode, coordsys) coordsys 'camera' (default), 'pixels' or 'data'.
  % 'camera': dx and dy are fractions of the half height of the view at the target,
  % dz a fraction of the distance to the target, in aspect-scaled units.
  % 'pixels': dx and dy are pixels of the axes, dz as for 'camera'.
  % 'data': dx, dy and dz are data units.
  % The camera position, the camera target ('movetarget') and the up vector become manual.
  narginchk(3, 6);
  nargoutchk(0, 0);
  [ax, args] = camAxesArgs(varargin);
  if (numel(args) < 3 || numel(args) > 5)
    error('Nelson:camdolly:offsetsExpected', 'dx, dy and dz expected.');
  end
  dx = args{1};
  dy = args{2};
  dz = args{3};
  if (~isDollyScalar(dx) || ~isDollyScalar(dy) || ~isDollyScalar(dz))
    error('Nelson:graphics:invalidCamOffset', 'dx, dy and dz must be real scalars.');
  end
  targetMode = 'movetarget';
  if (numel(args) >= 4)
    targetMode = lower(char(args{4}));
    if (~any(strcmp(targetMode, {'movetarget', 'fixtarget'})))
      error('Nelson:camdolly:invalidTargetMode', 'Target mode must be ''movetarget'' or ''fixtarget''.');
    end
  end
  coordsys = 'camera';
  if (numel(args) >= 5)
    coordsys = lower(char(args{5}));
    if (~any(strcmp(coordsys, {'camera', 'pixels', 'data'})))
      error('Nelson:camdolly:invalidCoordSys', 'Coordinate system must be ''camera'', ''pixels'' or ''data''.');
    end
  end
  [aspect, pos, tgt, offset, up] = camScaledFrame(ax);
  upVector = get(ax, 'CameraUpVector');
  if (strcmp(coordsys, 'data'))
    delta = double([dx, dy, dz]);
  else
    distance = norm(offset);
    if (distance == 0 || ~isfinite(distance))
      distance = 1;
    end
    forward = -offset / distance;
    right = cross(forward, up);
    rn = norm(right);
    if (rn == 0 || ~isfinite(rn))
      right = [1, 0, 0];
    else
      right = right / rn;
    end
    viewUp = cross(right, forward);
    halfHeight = distance * tan(get(ax, 'CameraViewAngle') * pi / 360);
    if (strcmp(coordsys, 'pixels'))
      box = getpixelposition(ax);
      halfPixels = max(min(box(3), box(4)) / 2, 1);
      dx = dx / halfPixels;
      dy = dy / halfPixels;
    end
    delta = (dx * halfHeight * right + dy * halfHeight * viewUp + dz * distance * forward) .* aspect;
  end
  if (strcmp(targetMode, 'movetarget'))
    set(ax, 'CameraPosition', pos + delta, 'CameraTarget', tgt + delta, 'CameraUpVector', upVector);
  else
    set(ax, 'CameraPosition', pos + delta, 'CameraUpVector', upVector);
  end
end
%=============================================================================
function tf = isDollyScalar(v)
  tf = isnumeric(v) && isscalar(v) && isreal(v) && isfinite(v);
end
%=============================================================================
