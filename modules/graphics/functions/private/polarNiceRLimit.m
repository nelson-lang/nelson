%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Automatic radial limits of a polar axes. The radial ticks take the finest
% step of 1, 2 or 5 times a power of ten giving at most five intervals (four
% for a step of mantissa 5); the upper limit is the data maximum rounded up to
% the next smaller step of the same sequence, or to a tick when that is closer.
function limits = polarNiceRLimit(maxRadius)
  if isempty(maxRadius) || ~isfinite(maxRadius) || maxRadius <= 0
    limits = [0 1];
    return
  end
  tol = 1e-9;
  step = 10 ^ (floor(log10(maxRadius)) - 2);
  for k = 1:12
    quantum = polarPreviousNiceStep(step);
    upper = min(cleanValue(ceil(maxRadius / quantum - tol) * quantum), ...
      cleanValue(ceil(maxRadius / step - tol) * step));
    if upper / step <= polarMaxRadialIntervals(step) + tol
      limits = [0 upper];
      return
    end
    step = polarNextNiceStep(step);
  end
  limits = [0 maxRadius];
end
%=============================================================================
function value = cleanValue(value)
  value = str2double(sprintf('%.12g', value));
end
%=============================================================================
