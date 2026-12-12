%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function Z = pagemtimes(varargin)
  % page products on the device: real and complex pages, 'transpose' and 'ctranspose' options and
  % expansion of the page dimensions; the other classes run on the host
  Z = [];
  if nargin == 2
    X = varargin{1};
    Y = varargin{2};
    tx = 'none';
    ty = 'none';
  elseif nargin == 4
    X = varargin{1};
    tx = varargin{2};
    Y = varargin{3};
    ty = varargin{4};
  else
    Z = nelson.gpu.internal.host('pagemtimes', varargin{:});
    return;
  end
  if isDeviceFloat(X) && isDeviceFloat(Y) && validOption(tx) && validOption(ty) ...
      && ndims(X) >= 2 && ndims(Y) >= 2
    X = applyOption(X, tx);
    Y = applyOption(Y, ty);
    sx = size(X);
    sy = size(Y);
    if sx(2) == sy(1) && all(sx > 0) && all(sy > 0) && sx(2) <= 4096
      [X, Y, ok] = expandPages(X, Y);
      if ok
        if isreal(X) && isreal(Y)
          Z = nelson.gpu.internal.pagemtimes(X, Y);
        elseif isreal(X)
          Z = complex(nelson.gpu.internal.pagemtimes(X, real(Y)), nelson.gpu.internal.pagemtimes(X, imag(Y)));
        elseif isreal(Y)
          Z = complex(nelson.gpu.internal.pagemtimes(real(X), Y), nelson.gpu.internal.pagemtimes(imag(X), Y));
        else
          xr = real(X);
          xi = imag(X);
          yr = real(Y);
          yi = imag(Y);
          Z = complex(nelson.gpu.internal.pagemtimes(xr, yr) - nelson.gpu.internal.pagemtimes(xi, yi), ...
            nelson.gpu.internal.pagemtimes(xr, yi) + nelson.gpu.internal.pagemtimes(xi, yr));
        end
        return;
      end
    end
  end
  Z = nelson.gpu.internal.host('pagemtimes', varargin{:});
end
%=============================================================================
function tf = isDeviceFloat(X)
  tf = isnumeric(X) && isfloat(X);
end
%=============================================================================
function tf = validOption(t)
  tf = (ischar(t) || isstring(t)) && any(strcmp(t, {'none', 'transpose', 'ctranspose'}));
end
%=============================================================================
function X = applyOption(X, t)
  if strcmp(t, 'transpose')
    X = pagetranspose(X);
  elseif strcmp(t, 'ctranspose')
    X = conj(pagetranspose(X));
  end
end
%=============================================================================
