%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Camera of ax in aspect-scaled units: each data coordinate divided by the
% DataAspectRatio. offset goes from the target to the camera, up is the
% camera up vector of length 1. The cam* commands move the camera there.
function [aspect, pos, tgt, offset, up] = camScaledFrame(ax)
  aspect = double(get(ax, 'DataAspectRatio'));
  if (numel(aspect) ~= 3 || any(~isfinite(aspect)) || any(aspect <= 0))
    aspect = [1, 1, 1];
  end
  pos = double(get(ax, 'CameraPosition'));
  tgt = double(get(ax, 'CameraTarget'));
  offset = (pos - tgt) ./ aspect;
  up = double(get(ax, 'CameraUpVector')) ./ aspect;
  n = norm(up);
  if (n == 0 || ~isfinite(n))
    up = [0, 0, 1];
  else
    up = up / n;
  end
end
%=============================================================================
