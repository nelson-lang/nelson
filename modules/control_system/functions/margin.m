%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = margin(varargin)
  % Gain and phase margins of a SISO LTI system.
  %
  % margin(sys)
  % [Gm, Pm, Wcg, Wcp] = margin(sys)
  % [Gm, Pm, Wcg, Wcp] = margin(mag, phase, w)
  %
  % Gm  : gain margin (absolute, 1/|G(j*Wcg)|)
  % Pm  : phase margin (degrees)
  % Wcg : phase crossover frequency (rad/s), where phase = -180 deg
  % Wcp : gain crossover frequency (rad/s), where |G| = 1 (0 dB)
  if nargin == 1 && lti.isModelArray(varargin{1})
    if nargout == 0
      lti.plotModels(@margin, nargout, varargin);
      return
    end
    models = lti.modelList(varargin{1});
    varargout = repmat({zeros(size(models))}, 1, nargout);
    for k = 1:numel(models)
      values = cell(1, nargout);
      [values{:}] = margin(models{k});
      for j = 1:nargout
        varargout{j}(k) = values{j};
      end
    end
    return
  end

  narginchk(1, 3);
  nargoutchk(0, 4);

  if (nargin == 1)
    [Gm, Pm, Wcg, Wcp] = marginFromSystem(varargin{1});
  elseif (nargin == 3)
    [Gm, Pm, Wcg, Wcp] = marginFromData(varargin{1}, varargin{2}, varargin{3});
  else
    error('Nelson:control_system:wrongNumberOfArguments', 'Wrong number of input arguments.');
  end

  if (nargout == 0)
    if (nargin == 1)
      bode(varargin{1});
    else
      error('Nelson:control_system:invalidOutputArgument', ...
        'margin with frequency-response data requires output arguments.');
    end
    return
  end

  varargout{1} = Gm;
  if (nargout > 1)
    varargout{2} = Pm;
  end
  if (nargout > 2)
    varargout{3} = Wcg;
  end
  if (nargout > 3)
    varargout{4} = Wcp;
  end
end
%=============================================================================
function [Gm, Pm, Wcg, Wcp] = marginFromSystem(sys)
  if ~islti(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end
  if ~issiso(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'SISO LTI model');
  end
  margins = allmargin(sys);
  Gm = Inf;
  Wcg = NaN;
  Pm = Inf;
  Wcp = NaN;
  if ~isempty(margins.GainMargin)
    % the margin that is the closest to one
    [~, k] = min(abs(log(margins.GainMargin)));
    Gm = margins.GainMargin(k);
    Wcg = margins.GMFrequency(k);
  end
  if ~isempty(margins.PhaseMargin)
    [~, k] = min(abs(margins.PhaseMargin));
    Pm = margins.PhaseMargin(k);
    Wcp = margins.PMFrequency(k);
  end
end
%=============================================================================
function [Gm, Pm, Wcg, Wcp] = marginFromData(mag, phaseDeg, w)
  if (~isnumeric(mag) || ~isnumeric(phaseDeg) || ~isnumeric(w))
    error('Nelson:control_system:invalidType', '%s expected.', 'numeric');
  end
  mag = real(mag(:)).';
  phaseDeg = real(phaseDeg(:)).';
  w = real(w(:)).';
  if (numel(mag) ~= numel(w) || numel(phaseDeg) ~= numel(w))
    error('Nelson:control_system:invalidSize', '%s', 'mag, phase and w must have the same number of elements.');
  end
  [w, order] = sort(w);
  mag = mag(order);
  phaseDeg = phaseDeg(order);
  logw = log10(w);

  % Gain crossover (|G| = 1) -> phase margin.
  d = mag - 1;
  idx = find(d(1:end - 1) .* d(2:end) < 0);
  Wcp = NaN;
  Pm = Inf;
  for k = idx(:).'
    wc = crossFrequency(logw(k), logw(k + 1), mag(k) - 1, mag(k + 1) - 1);
    candidate = 180 + linearInterp(logw, phaseDeg, wc);
    if (candidate < Pm)
      Pm = candidate;
      Wcp = 10 ^ wc;
    end
  end

  % Phase crossover (negative real axis) -> gain margin.
  s = sin(phaseDeg * pi / 180);
  c = cos(phaseDeg * pi / 180);
  idx = find((s(1:end - 1) .* s(2:end) < 0) & ((c(1:end - 1) < 0) | (c(2:end) < 0)));
  Wcg = NaN;
  Gm = Inf;
  for k = idx(:).'
    wc = crossFrequency(logw(k), logw(k + 1), s(k), s(k + 1));
    candidate = 1 / (10 ^ linearInterp(logw, log10(mag), wc));
    if (candidate < Gm)
      Gm = candidate;
      Wcg = 10 ^ wc;
    end
  end
end
%=============================================================================
function x = crossFrequency(x0, x1, f0, f1)
  if (f1 == f0)
    x = x0;
  else
    x = x0 - f0 * (x1 - x0) / (f1 - f0);
  end
end
%=============================================================================
function y = linearInterp(x, v, xq)
  if (xq <= x(1))
    y = v(1);
    return
  end
  if (xq >= x(end))
    y = v(end);
    return
  end
  k = find(x <= xq, 1, 'last');
  if (x(k + 1) == x(k))
    y = v(k);
  else
    t = (xq - x(k)) / (x(k + 1) - x(k));
    y = v(k) + t * (v(k + 1) - v(k));
  end
end
%=============================================================================
