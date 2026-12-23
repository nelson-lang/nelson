%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [H, w] = freqresp(sys, w, unit)
  % response at some frequencies, estimated between the known ones
  narginchk(1, 3);
  nargoutchk(0, 2);
  if nargin < 2
    w = sys.Frequency * frd.unitFactor(sys.FrequencyUnitValue, sys.TimeUnitValue);
  end
  if nargin < 3
    unit = 'rad/TimeUnit';
  end
  factor = frd.unitFactor(frd.unitName(unit), sys.TimeUnitValue) / ...
    frd.unitFactor(sys.FrequencyUnitValue, sys.TimeUnitValue);
  [points, ~, position] = unique(w(:) * factor);
  known = sys.FrequencyValue;
  for k = 1:numel(points)
    % a conversion of units must not move a known frequency
    [distance, closest] = min(abs(known - points(k)));
    if distance <= 1e-12 * abs(points(k))
      points(k) = known(closest);
    end
  end
  result = absorbDelay(interp(sys, points));
  H = result.ResponseData;
  sz = size(H);
  H = reshape(H(:, :, position, :), [sz(1), sz(2), numel(w), sz(4:end)]);
end
%=============================================================================
