%=============================================================================
% Copyright (c) 2017 October Daniel Mårtensson (Swedish Embedded Control Systems Toolbox)
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = freqresp(varargin)
  % Computes the frequency response from a transfer function or state space model
  % [H, wout] = freqresp(sys, w)
  % H = freqresp(sys, w)

  narginchk(2, 2);
  nargoutchk(0, 2);

  sys = varargin{1};
  if ~islti(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end

  Ts = sys.Ts;
  w = varargin{2};
  wout = w;
  L = length(w); % Number of frequency elements
  if isa(sys, 'ss')
    % evaluate the state-space model directly so a descriptor matrix E is honoured
    A = sys.A;
    B = sys.B;
    C = sys.C;
    D = sys.D;
    E = sys.E;
    if isempty(E)
      E = eye(size(A, 1));
    end
    H = zeros(size(D, 1), size(D, 2), L);
    for k = 1:L
      if (Ts > 0)
        s = exp(1i * wout(k) * Ts);
      else
        s = 1i * wout(k);
      end
      H(:, :, k) = C * ((s * E - A) \ B) + D;
    end
    varargout{1} = H;
    if nargout > 1
      varargout{2} = wout;
    end
    return
  end
  sys = tf(sys);
  H = zeros(size(sys, 1), size(sys, 2), L);
  delay = 0;
  for i = 1:size(sys, 1)
    for j = 1:size(sys, 2)
      % Get numerator vector and denominator vector
      a = sys(i, j).Numerator{1};
      b = sys(i, j).Denominator{1};

      % Numerator and denominator need to be the same length
      if (length(a) > length(b))
        b = [zeros(1, size(a, 2) - size(b, 2)) b];
      elseif (length(a) < length(b))
        a = [zeros(1, size(b, 2) - size(a, 2)) a];
      end

      N = length(b); % Number of denominators
      wout = w;
      % Evaluate transfer function
      h = Ts;
      if (Ts > 0) % Discrete model
        for k = 1:L
          H(i, j, k) = (a * fliplr((exp(1i * wout(k) * h)) .^ (0:N - 1)).') / (b * fliplr((exp(1i * wout(k) * h)) .^ (0:N - 1)).') * exp(-delay * exp(1i * wout(k) * h));
        end
      else % Continuous
        for k = 1:L
          H(i, j, k) = (a * fliplr((1i * wout(k)) .^ (0:N - 1)).') / (b * fliplr((1i * wout(k)) .^ (0:N - 1)).') * exp(-delay * 1i * wout(k));
        end
      end
    end
  end
  varargout{1} = H;
  if nargout > 1
    varargout{2} = wout;
  end
end
