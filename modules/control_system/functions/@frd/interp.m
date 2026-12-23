%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = interp(sys, w)
  % response estimated at other frequencies, NaN outside of the known ones
  if lti.isModelArray(sys)
    res = lti.mapModels(@interp, sys, w);
    return
  end
  narginchk(2, 2);
  nargoutchk(0, 1);
  if ~isnumeric(w) || ~isreal(w) || any(isnan(w(:)))
    error('Nelson:control_system:invalidType', '%s expected.', 'Vector of real frequencies');
  end
  known = sys.FrequencyValue;
  w = sort(reshape(double(w), [], 1));
  [ny, nu] = size(sys);
  values = NaN(ny, nu, numel(w));
  for k = 1:numel(w)
    right = find(known >= w(k), 1);
    if isempty(right) || (right == 1 && known(1) ~= w(k))
      continue
    end
    if known(right) == w(k)
      values(:, :, k) = sys.ResponseValue(:, :, right);
    else
      pair = known([right - 1, right]);
      values(:, :, k) = between(sys.ResponseValue(:, :, right - 1), sys.ResponseValue(:, :, right), pair, w(k));
    end
  end
  res = sys;
  res.FrequencyValue = w;
  res.ResponseValue = values;
end
%=============================================================================
function value = between(first, second, known, w)
  % the magnitude is a power of the frequency, and the phase follows its logarithm
  ratio = (w - known(1)) / (known(2) - known(1));
  value = first + ratio * (second - first);
  if known(1) > 0
    ratio = log(w / known(1)) / log(known(2) / known(1));
  end
  isUsable = first ~= 0 & second ~= 0;
  first = first(isUsable);
  quotient = second(isUsable) ./ first;
  value(isUsable) = first .* exp(ratio * log(quotient));
end
%=============================================================================
