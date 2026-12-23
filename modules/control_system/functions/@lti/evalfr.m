%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function H = evalfr(sys, x)
  % response of the model at one complex frequency
  if lti.isModelArray(sys)
    H = lti.mapModels(@evalfr, sys, x);
    return
  end
  narginchk(2, 2);
  nargoutchk(0, 1);
  if isa(sys, 'ss')
    [A, B, C, D, E, delays] = fullMatrices(sys);
    H = D;
    if ~isempty(A)
      if isempty(E)
        E = eye(size(A, 1));
      end
      H = D + C * ((x * E - A) \ B);
    end
    if ~isempty(delays)
      H = closeInternalDelays(H, delayFactor(sys, x, delays));
    end
  else
    terms = channelTerms(sys);
    H = zeros(size(terms));
    for k = 1:numel(terms)
      if isa(sys, 'zpk')
        H(k) = terms{k}{3} * prod(x - terms{k}{1}) / prod(x - terms{k}{2});
      else
        H(k) = polyval(terms{k}{1}, x) / polyval(terms{k}{2}, x);
      end
    end
  end
  if lti.hasChannelDelay(sys)
    H = H .* delayFactor(sys, x, lti.channelDelays(sys));
  end
end
%=============================================================================
function factor = delayFactor(sys, x, delays)
  if sys.TsValue == 0
    factor = exp(-x * delays);
  else
    factor = x .^ -delays;
  end
end
%=============================================================================
function H = closeInternalDelays(H, factor)
  % the last inputs are the last outputs multiplied by their delay factor
  count = numel(factor);
  y = 1:size(H, 1) - count;
  u = 1:size(H, 2) - count;
  w = numel(u) + (1:count);
  z = numel(y) + (1:count);
  delayed = H(:, w) .* reshape(factor, 1, []);
  H = H(y, u) + delayed(y, :) * ((eye(count) - delayed(z, :)) \ H(z, u));
end
%=============================================================================
