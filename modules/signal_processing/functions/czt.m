%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function y = czt(varargin)
  % Chirp Z-transform.
  % y = czt(x)
  % y = czt(x, m)
  % y = czt(x, m, w)
  % y = czt(x, m, w, a)
  %
  % y(k + 1) is the Z-transform of x at z = a * w ^ (-k), k = 0 ... m - 1.
  narginchk(1, 4);
  nargoutchk(0, 1);
  x = varargin{1};
  if ~isnumeric(x) || isempty(x) || ndims(x) > 2
    error('Nelson:signal:czt:invalidSignal', 'Input signal must be a nonempty numeric vector or matrix.');
  end
  if ~isfloat(x)
    x = double(x);
  end
  isRowInput = (size(x, 1) == 1);
  if isRowInput
    x = x(:);
  end
  n = size(x, 1);

  m = n;
  if nargin > 1 && ~isempty(varargin{2})
    m = varargin{2};
    if ~isnumeric(m) || ~isscalar(m) || ~isreal(m) || ~isfinite(m) || m ~= fix(m) || m < 1
      error('Nelson:signal:czt:invalidLength', 'Transform length must be a positive integer scalar.');
    end
    m = double(m);
  end
  w = exp(-2i * pi / m);
  if nargin > 2 && ~isempty(varargin{3})
    w = varargin{3};
    if ~isnumeric(w) || ~isscalar(w)
      error('Nelson:signal:czt:invalidRatio', 'Ratio between contour points must be a numeric scalar.');
    end
    w = double(w);
  end
  a = 1;
  if nargin > 3 && ~isempty(varargin{4})
    a = varargin{4};
    if ~isnumeric(a) || ~isscalar(a)
      error('Nelson:signal:czt:invalidStart', 'Contour starting point must be a numeric scalar.');
    end
    a = double(a);
  end

  % Bluestein's identity n * k = (n ^ 2 + k ^ 2 - (k - n) ^ 2) / 2 turns the
  % transform into a convolution with a chirp, done with power of two FFTs.
  transformLength = 2 ^ nextpow2(n + m - 1);
  lag = (-(n - 1):(max(m, n) - 1)).';
  chirp = complex(w) .^ ((lag .^ 2) / 2);
  index = (0:n - 1).';
  modulated = x .* ((complex(a) .^ (-index)) .* chirp(n + index));
  kernel = 1 ./ chirp(1:n + m - 1);
  product = fft(modulated, transformLength, 1) .* fft(kernel, transformLength, 1);
  convolution = ifft(product, [], 1);
  y = convolution(n:n + m - 1, :) .* chirp(n:n + m - 1);

  if isRowInput
    y = y.';
  end
end
%=============================================================================
