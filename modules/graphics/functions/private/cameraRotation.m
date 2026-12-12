%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [position, upVector] = cameraRotation(a, b, dar, up, dtheta, dphi, coordsys, direction)
  % turns point a and the up vector around b: dtheta about the direction ('data')
  % or the up vector ('camera'), then dphi about the right axis, in units scaled by dar
  narginchk(6, 8);
  if nargin < 7
    coordsys = 'data';
  end
  if nargin < 8
    direction = [0, 0, 1];
  end
  if ~isCamAngle(dtheta) || ~isCamAngle(dphi)
    error('Nelson:graphics:invalidCamAngle', 'Rotation angles must be real scalars.');
  end
  aspect = double(dar(:).');
  offset = (double(a(:).') - double(b(:).')) ./ aspect;
  upScaled = double(up(:).') ./ aspect;
  upScaled = upScaled / norm(upScaled);
  if strcmpi(coordsys, 'camera')
    turnAxis = camOrthoUnit(upScaled, offset);
  else
    turnAxis = camDirection(direction);
  end
  offset = camRotateVector(offset, turnAxis, dtheta);
  upScaled = camRotateVector(upScaled, turnAxis, dtheta);
  right = cross(-offset, upScaled);
  offset = camRotateVector(offset, right, -dphi);
  upScaled = camRotateVector(upScaled, right, -dphi);
  position = double(b(:).') + offset .* aspect;
  upVector = camOrthoUnit(upScaled, offset) .* aspect;
end
%=============================================================================
function tf = isCamAngle(v)
  tf = isnumeric(v) && isscalar(v) && isreal(v) && isfinite(v);
end
%=============================================================================
