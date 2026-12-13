%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = cceps(varargin)
  % Complex cepstrum of a real sequence.
  % xhat = cceps(x)
  % [xhat, nd] = cceps(x)
  % [xhat, nd, xhat1] = cceps(x)
  % [...] = cceps(x, n)
  narginchk(1, 2);
  nargoutchk(0, 3);
  x = varargin{1};
  if ~isnumeric(x) || ~isreal(x) || isempty(x) || ~isvector(x)
    error('Nelson:signal:cceps:invalidSignal', 'Input signal must be a real vector.');
  end
  isRowInput = (size(x, 1) == 1);
  x = x(:);
  if ~isfloat(x)
    x = double(x);
  end
  n = numel(x);
  if nargin > 1 && ~isempty(varargin{2})
    n = varargin{2};
    if ~isnumeric(n) || ~isscalar(n) || ~isreal(n) || ~isfinite(n) || n ~= fix(n) || n < 1
      error('Nelson:signal:cceps:invalidLength', 'Cepstrum length must be a positive integer scalar.');
    end
    n = double(n);
    if numel(x) > n
      x = x(1:n);
    end
  end

  spectrum = fft(x, n);
  if any(spectrum == 0)
    error('Nelson:signal:cceps:zeroSpectrum', ...
      'The Fourier transform of the input signal has zero values: its complex cepstrum is not defined.');
  end
  [phase, nd] = continuousPhase(angle(spectrum));
  xhat = real(ifft(log(abs(spectrum)) + 1i * phase));
  if isRowInput
    xhat = xhat.';
  end
  varargout{1} = xhat;
  if nargout > 1
    varargout{2} = nd;
  end
  if nargout > 2
    xhat1 = cepstrumFromRoots(x, n);
    if isRowInput
      xhat1 = xhat1.';
    end
    varargout{3} = xhat1;
  end
end
%=============================================================================
function [phase, nd] = continuousPhase(phase)
  % Unwrapped phase without its linear part: a circular delay of nd samples
  % is added so that the phase comes back to zero at the Nyquist frequency.
  count = numel(phase);
  nd = 0;
  if count < 2
    return
  end
  phase = unwrap(phase);
  half = fix((count + 1) / 2);
  nd = round(phase(half + 1) / pi);
  phase = phase - (pi * nd / half) * (0:count - 1).';
end
%=============================================================================
function xhat1 = cepstrumFromRoots(x, n)
  % Complex cepstrum from the roots of the Z-transform of x. With
  %   X(z) = A * z^(-r) * prod(1 - a(k) * z^(-1)) * prod(1 - b(k) * z)
  % where abs(a(k)) <= 1 and abs(b(k)) < 1, and without the delay z^(-r):
  %   xhat(0) = log(abs(A))
  %   xhat(m) = -sum(a .^ m) / m  and  xhat(-m) = -sum(b .^ m) / m,  m > 0
  first = find(x ~= 0, 1, 'first');
  last = find(x ~= 0, 1, 'last');
  coefficients = double(x(first:last));
  zerosOfX = roots(coefficients);
  inside = zerosOfX(abs(zerosOfX) <= 1);
  outside = zerosOfX(abs(zerosOfX) > 1);
  gain = coefficients(1) * prod(-outside);

  xhat1 = zeros(n, 1);
  xhat1(1) = log(abs(gain));
  positiveCount = ceil(n / 2) - 1;
  negativeCount = floor(n / 2);
  if positiveCount > 0 && ~isempty(inside)
    m = (1:positiveCount).';
    xhat1(1 + m) = -real(sum(inside.' .^ m, 2)) ./ m;
  end
  if negativeCount > 0 && ~isempty(outside)
    m = (1:negativeCount).';
    xhat1(n + 1 - m) = -real(sum((1 ./ outside.') .^ m, 2)) ./ m;
  end
  xhat1 = cast(xhat1, class(x));
end
%=============================================================================
