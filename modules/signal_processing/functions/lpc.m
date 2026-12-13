%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = lpc(varargin)
  % Linear prediction filter coefficients (autocorrelation method).
  % a = lpc(x)
  % a = lpc(x, p)
  % [a, g] = lpc(...)
  narginchk(1, 2);
  nargoutchk(0, 2);
  x = varargin{1};
  if ~isnumeric(x) || isempty(x) || ndims(x) > 2
    error('Nelson:signal:lpc:invalidSignal', 'Input signal must be a nonempty numeric vector or matrix.');
  end
  if ~isfloat(x)
    x = double(x);
  end
  if isvector(x)
    x = x(:);
  end
  sampleCount = size(x, 1);

  if nargin < 2 || isempty(varargin{2})
    order = sampleCount - 1;
  else
    order = varargin{2};
    if ~isnumeric(order) || ~isscalar(order) || ~isreal(order) || ~isfinite(order) ...
        || order ~= fix(order) || order < 0
      error('Nelson:signal:lpc:invalidOrder', 'Prediction order must be a nonnegative integer scalar.');
    end
    order = double(order);
    if order > sampleCount
      error('Nelson:signal:lpc:orderTooLarge', ...
        'Prediction order must be less than or equal to the length of the input signal.');
    end
  end

  % biased autocorrelation estimate of each column, by the power spectrum
  transformLength = 2 ^ nextpow2(2 * sampleCount - 1);
  spectrum = fft(x, transformLength, 1);
  correlation = ifft(abs(spectrum) .^ 2, [], 1) ./ sampleCount;
  if isreal(x)
    correlation = real(correlation);
  end
  if size(correlation, 1) < order + 1
    correlation(order + 1, :) = 0;
  end

  [a, g] = levinson(correlation, order);
  varargout{1} = a;
  if nargout > 1
    varargout{2} = real(g);
  end
end
%=============================================================================
