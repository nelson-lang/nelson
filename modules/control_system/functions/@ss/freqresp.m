%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = freqresp(varargin)
  % Frequency response of a state-space model, evaluated on the realization:
  % H = D + C * ((s * E - A) \ B), with s = 1i * w in continuous time and
  % s = exp(1i * w * Ts) in discrete time. Solving the state equations keeps
  % the accuracy of (A, B, C, D) instead of going through a transfer function.
  % [H, wout] = freqresp(sys, w)
  % H = freqresp(sys, w)

  narginchk(2, 2);
  nargoutchk(0, 2);

  sys = varargin{1};
  w = varargin{2};

  [p, m] = size(sys);
  A = sys.A;
  B = sys.B;
  C = sys.C;
  D = sys.D;
  E = sys.E;
  if isempty(E)
    E = eye(size(A, 1));
  end

  L = numel(w);
  H = zeros(p, m, L);
  discrete = (sys.Ts > 0);
  for k = 1:L
    if discrete
      s = exp(1i * w(k) * sys.Ts);
    else
      s = 1i * w(k);
    end
    if isempty(A)
      H(:, :, k) = D;
    else
      H(:, :, k) = C * ((s * E - A) \ B) + D;
    end
  end

  varargout{1} = H;
  if nargout > 1
    varargout{2} = w;
  end
end
%=============================================================================
