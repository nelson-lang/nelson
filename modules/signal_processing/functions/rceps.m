%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = rceps(x)
  % Real cepstrum and minimum phase reconstruction of a real sequence.
  % y = rceps(x)
  % [y, ym] = rceps(x)
  narginchk(1, 1);
  nargoutchk(0, 2);
  if ~isnumeric(x) || ~isreal(x) || isempty(x) || ~isvector(x)
    error('Nelson:signal:rceps:invalidSignal', 'Input signal must be a real vector.');
  end
  isRowInput = (size(x, 1) == 1);
  x = x(:);
  if ~isfloat(x)
    x = double(x);
  end
  n = numel(x);

  spectrum = fft(x);
  if any(spectrum == 0)
    error('Nelson:signal:rceps:zeroSpectrum', ...
      'The Fourier transform of the input signal has zero values: its real cepstrum is not defined.');
  end
  y = real(ifft(log(abs(spectrum))));

  if nargout > 1
    % A minimum phase sequence has a causal complex cepstrum: the anticausal
    % half of the real cepstrum is folded onto the causal half.
    half = floor((n - 1) / 2);
    if mod(n, 2) == 0
      window = [1; 2 * ones(half, 1); 1; zeros(half, 1)];
    else
      window = [1; 2 * ones(half, 1); zeros(half, 1)];
    end
    ym = real(ifft(exp(fft(window .* y))));
    if isRowInput
      ym = ym.';
    end
    varargout{2} = ym;
  end
  if isRowInput
    y = y.';
  end
  varargout{1} = y;
end
%=============================================================================
