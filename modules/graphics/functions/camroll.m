%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function camroll(varargin)
  % camroll(dtheta), camroll(ax, dtheta)
  % Turns the camera up vector about the viewing axis by dtheta degrees, in
  % aspect-scaled units. The up vector is stored with length 1 and becomes manual.
  narginchk(1, 2);
  nargoutchk(0, 0);
  [ax, args] = camAxesArgs(varargin);
  if (numel(args) ~= 1)
    error('Nelson:camroll:singleRollAngleExpected', 'A single roll angle expected.');
  end
  dtheta = args{1};
  if (~(isnumeric(dtheta) && isscalar(dtheta) && isreal(dtheta) && isfinite(dtheta)))
    error('Nelson:graphics:invalidRollAngle', 'Roll angle must be a real scalar.');
  end
  [aspect, ~, ~, offset, up] = camScaledFrame(ax);
  up = camRotateVector(camOrthoUnit(up, offset), offset, -dtheta) .* aspect;
  set(ax, 'CameraUpVector', up / norm(up));
end
%=============================================================================
