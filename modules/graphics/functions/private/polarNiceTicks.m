%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Radial ticks of a polar axes for the given limits: the finest step of 1, 2
% or 5 times a power of ten giving at most five intervals (four for a step of
% mantissa 5), on the multiples of the step inside the limits.
function ticks = polarNiceTicks(limits)
  rmin = limits(1);
  rmax = limits(2);
  if ~(isfinite(rmin) && isfinite(rmax)) || rmax <= rmin
    ticks = 0:0.2:1;
    return
  end
  tol = 1e-9;
  span = rmax - rmin;
  step = 10 ^ (floor(log10(span)) - 2);
  for k = 1:12
    if span / step <= polarMaxRadialIntervals(step) + tol
      break
    end
    step = polarNextNiceStep(step);
  end
  first = ceil(rmin / step - tol);
  last = floor(rmax / step + tol);
  ticks = (first:last) * step;
  for k = 1:numel(ticks)
    ticks(k) = str2double(sprintf('%.12g', ticks(k)));
  end
end
%=============================================================================
