%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = pade(sys, varargin)
  % replaces the delays by the response of rational models
  % sysx = pade(sys, N)
  % sysx = pade(sys, NU, NY, NINT)
  if lti.isModelArray(sys)
    res = lti.mapModels(@pade, sys, varargin{:});
    return
  end
  narginchk(2, 4);
  nargoutchk(0, 1);
  if sys.TsValue ~= 0
    res = absorbResponseDelays(sys);
    return
  end
  orders = varargin;
  orders(end + 1:3) = orders(end);
  [ny, nu] = size(sys);
  delays = {repmat(sys.InputDelay.', ny, 1), repmat(sys.OutputDelay, 1, nu), sys.IODelay};
  s = 1i * sys.FrequencyValue * frd.unitFactor(sys.FrequencyUnitValue, sys.TimeUnitValue);
  res = sys;
  res.InputDelayValue = 0;
  res.OutputDelayValue = 0;
  res.IODelayValue = 0;
  for k = 1:3
    for i = 1:ny * nu
      delay = delays{k}(i);
      if delay == 0
        continue
      end
      [num, den] = pade(delay, max(orders{k}(:)));
      [row, column] = ind2sub([ny, nu], i);
      factor = reshape(polyval(num, s) ./ polyval(den, s), 1, 1, []);
      res.ResponseValue(row, column, :) = res.ResponseValue(row, column, :) .* factor;
    end
  end
end
%=============================================================================
