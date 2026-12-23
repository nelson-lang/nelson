%=============================================================================
% Copyright (c) 2017 September Daniel Mårtensson (Swedish Embedded Control Systems Toolbox)
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = d2c(varargin)
  if lti.isModelArray(varargin{:})
    varargout = lti.mapOutputs(nargout, @d2c, varargin);
    return
  end

  narginchk(1, 3);
  nargoutchk(0, 1);

  sys = varargin{1};
  if ~isdt(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'Discrete model');
  end
  [method, w0] = lti.conversionMethod(varargin, false);
  if method == 'M'
    varargout{1} = matched(sys);
    return
  end
  sys = explicitForm(sys);

  if strcmp(method, 'Z')
    sysc = d2c_zoh(sys);
  elseif strcmp(method, 'F')
    sysc = d2c_foh(sys);
  else
    Ts = sys.Ts;
    if strcmp(method, 'P')
      beta = w0 / tan(w0 * Ts / 2);
    else % 'T'
      beta = 2 / Ts;
    end

    sysc = d2c_prewarp(sys, beta);
  end
  varargout{1} = sysc;
end
%=============================================================================
function sysc = d2c_zoh(sys)
  [A, B, C, D] = fullMatrices(sys);
  n = size(A, 1);
  if n > 0
    m = size(B, 2);
    M = [A, B; zeros(m, n), eye(m)];
    M = realIfPossible(logm(M), M);
    M(abs(M) <= 10 * eps * norm(M, 1)) = 0;
    M = M / sys.Ts;
    A = M(1:n, 1:n);
    B = M(1:n, n + 1:end);
  end
  sysc = continuousModel(sys, A, B, C, D);
end
%=============================================================================
function sysc = d2c_prewarp(sys, beta)
  [A, B, C, D] = fullMatrices(sys);
  if ~isempty(A)
    n = size(A, 1);
    half = (A + eye(n)) / 2;
    B = half \ B * (beta / 2);
    D = withoutRounding(D, C * B / beta);
    C = C / half;
    A = half \ (A - eye(n)) * (beta / 2);
  end
  sysc = continuousModel(sys, A, B, C, D);
end
%=============================================================================
function sysc = continuousModel(sys, A, B, C, D)
  % the delays become durations
  sysc = sys;
  sysc.TsValue = 0;
  sysc.InputDelayValue = sys.InputDelay * sys.Ts;
  sysc.OutputDelayValue = sys.OutputDelay * sys.Ts;
  sysc = withMatrices(sysc, A, B, C, D, [], sys.InternalDelayValue * sys.Ts);
end
%=============================================================================
function sysc = d2c_foh(sys)
  [Ad, Bd, C, D] = fullMatrices(sys);
  n = size(Ad, 1);
  A = Ad;
  B = Bd;
  if n > 0
    A = logm(Ad);
    M = expm([A, eye(n), zeros(n); zeros(n, 2 * n), eye(n); zeros(n, 3 * n)]);
    step = M(1:n, n + 1:2 * n);
    ramp = M(1:n, 2 * n + 1:end);
    B = (step + Ad * ramp - ramp) \ Bd;
    D = withoutRounding(D, C * ramp * B);
    A = realIfPossible(A, Ad) / sys.Ts;
    B = realIfPossible(B, Bd) / sys.Ts;
    D = realIfPossible(D, sys.D);
  end
  sysc = continuousModel(sys, A, B, C, D);
end
%=============================================================================
function D = withoutRounding(D, term)
  % D - term, where a difference at rounding level is zero
  level = 100 * eps * (abs(D) + abs(term));
  D = D - term;
  D(abs(D) <= level) = 0;
end
%=============================================================================
function value = realIfPossible(value, source)
  if isreal(source) && norm(imag(value), 1) <= 1e-8 * norm(value, 1)
    value = real(value);
  end
end
%=============================================================================
function sysc = matched(sys)
  if ~issiso(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'SISO LTI model');
  end
  if ~isempty(sys.InternalDelay)
    error('Nelson:control_system:internalDelayNotSupported', ...
      'This operation is not supported for models with internal delays.');
  end
  [A, B, C, D] = fullMatrices(explicitForm(ss(d2c(zpk(lti.undelayed(sys)), 'matched'))));
  sysc = continuousModel(sys, A, B, C, D);
  sysc.StateNameValue = {};
  sysc.StatePathValue = {};
  sysc.StateUnitValue = {};
end
%=============================================================================
