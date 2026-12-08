%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function keep = polarKeptThetaTicks(ticks, thetaLim, thetaAxisUnits)
  % On a full turn whose two limits are ticks, both ticks fall at the same
  % angle and one is dropped: the first when 0 lies strictly inside the
  % limits, the last otherwise.
  keep = true(size(ticks));
  fullCircle = 360;
  if strcmp(thetaAxisUnits, 'radians')
    fullCircle = 2 * pi;
  end
  if numel(ticks) < 2 || abs(abs(thetaLim(2) - thetaLim(1)) - fullCircle) > 1e-12 ...
      || abs(ticks(1) - thetaLim(1)) > 1e-12 || abs(ticks(end) - thetaLim(2)) > 1e-12
    return
  end
  if thetaLim(1) < 0 && thetaLim(2) > 0
    keep(1) = false;
  else
    keep(end) = false;
  end
end
%=============================================================================
