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
  % H = freqresp(sys, w, frequencyUnit)
  if lti.isModelArray(varargin{:})
    [H, w] = freqresp(lti.selectModels(varargin{1}, {1}), varargin{2:end});
    sz = [size(H, 1), size(H, 2), size(H, 3), size(lti.modelList(varargin{1}))];
    varargout = {reshape(lti.mapModels(@freqresp, varargin{:}), sz), w};
    return
  end

  narginchk(2, 3);
  nargoutchk(0, 2);

  sys = varargin{1};
  if ~islti(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end

  Ts = sys.Ts;
  w = varargin{2};
  if nargin > 2
    varargout{1} = freqresp(sys, w * frd.unitFactor(frd.unitName(varargin{3}), sys.TimeUnit));
    varargout{2} = w;
    return
  end
  if isa(sys, 'ss') && ~isempty(sys.InternalDelay)
    varargout{1} = responseWithInternalDelays(sys, w);
    varargout{2} = w;
    return
  end
  sys = tf(sys);
  delays = lti.channelDelays(sys);
  L = length(w); % Number of frequency elements
  H = zeros(size(sys, 1), size(sys, 2), L);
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
      h = abs(Ts);
      if (Ts ~= 0) % Discrete model
        for k = 1:L
          H(i, j, k) = (a * fliplr((exp(1i * wout(k) * h)) .^ (0:N - 1)).') / (b * fliplr((exp(1i * wout(k) * h)) .^ (0:N - 1)).') * exp(-1i * wout(k) * h * delays(i, j));
        end
      else % Continuous
        for k = 1:L
          H(i, j, k) = (a * fliplr((1i * wout(k)) .^ (0:N - 1)).') / (b * fliplr((1i * wout(k)) .^ (0:N - 1)).') * exp(-1i * wout(k) * delays(i, j));
        end
      end
    end
  end
  varargout{1} = H;
  if nargout > 1
    varargout{2} = wout;
  end
end
%=============================================================================
function H = responseWithInternalDelays(sys, w)
  H = zeros(size(sys, 1), size(sys, 2), numel(w));
  points = 1i * w;
  if sys.Ts ~= 0
    points = exp(points * abs(sys.Ts));
  end
  for k = 1:numel(w)
    H(:, :, k) = evalfr(sys, points(k));
  end
end
%=============================================================================
