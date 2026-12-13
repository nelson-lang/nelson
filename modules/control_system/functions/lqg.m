%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = lqg(varargin)
  % Linear-Quadratic-Gaussian (LQG) design
  % reg = lqg(sys, QXU, QWV)
  % reg = lqg(sys, QXU, QWV, QI)
  % reg = lqg(sys, QXU, QWV, QI, '1dof')
  % reg = lqg(sys, QXU, QWV, QI, '2dof')
  % reg = lqg(..., 'current')
  % [reg, info] = lqg(...)
  %
  % Plant: dx/dt = A x + B u + w, y = C x + D u + v
  % QXU weights [x; u], QWV is the covariance of [w; v], QI weights the
  % integral of the tracking error r - y.

  narginchk(3, 6);
  nargoutchk(0, 2);

  sys = varargin{1};
  if ~islti(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end
  sys = ss(sys);
  QXU = varargin{2};
  QWV = varargin{3};
  [QI, dof, useCurrent] = parseOptions(varargin(4:end));

  A = sys.A;
  B = sys.B;
  C = sys.C;
  D = sys.D;
  Ts = sys.Ts;
  n = size(A, 1);
  nu = size(B, 2);
  ny = size(C, 1);
  isDiscrete = (Ts > 0) || (Ts == -1);

  if ~isempty(sys.E) && ~isequal(sys.E, eye(n))
    error('Nelson:control_system:descriptorNotSupported', 'Descriptor state-space models are not supported.');
  end
  if useCurrent && ~isDiscrete
    error('Nelson:control_system:discreteTimeModelExpected', ...
      'The ''current'' option requires a discrete-time model.');
  end

  QXU = checkWeight(QXU, n + nu, 2);
  QWV = checkWeight(QWV, n + ny, 3);
  hasIntegrator = ~isempty(QI);
  if hasIntegrator
    QI = checkWeight(QI, ny, 4);
  end

  xIdx = 1:n;
  Q = QXU(xIdx, xIdx);
  R = QXU(n + 1:end, n + 1:end);
  N = QXU(xIdx, n + 1:end);
  W = QWV(xIdx, xIdx);
  V = QWV(n + 1:end, n + 1:end);
  S = QWV(xIdx, n + 1:end);

  if isDiscrete
    if Ts > 0
      integratorGain = Ts;
    else
      integratorGain = 1;
    end
  else
    integratorGain = 1;
  end

  % state-feedback gain, on the plant augmented with the integrators
  if hasIntegrator
    if isDiscrete
      Aa = [A, zeros(n, ny); -integratorGain * C, eye(ny)];
      Ba = [B; -integratorGain * D];
    else
      Aa = [A, zeros(n, ny); -C, zeros(ny, ny)];
      Ba = [B; -D];
    end
    Qa = blkdiag(Q, QI);
    Na = [N; zeros(ny, nu)];
  else
    Aa = A;
    Ba = B;
    Qa = Q;
    Na = N;
  end
  na = size(Aa, 1);
  if isDiscrete
    [X, ~, K] = dare(Aa, Ba, Qa, R, Na, eye(na));
  else
    [X, ~, K] = care(Aa, Ba, Qa, R, Na, eye(na));
  end
  Kx = K(:, xIdx);
  Ki = K(:, n + 1:end);

  % Kalman estimator gain
  Kw = [];
  Mx = [];
  Mw = [];
  if isDiscrete
    [P, ~, G] = dare(A', C', W, V, S, eye(n));
    L = G';
    innovationCovariance = C * P * C' + V;
    Mx = (P * C') / innovationCovariance;
    Mw = S / innovationCovariance;
    Kw = (Ba' * X * Ba + R) \ (Ba' * X(:, xIdx));
  else
    [~, ~, G] = care(A', C', W, V, S, eye(n));
    L = G';
  end

  % control law u = Cx * xe + Ci * xi + Dy * y
  if useCurrent
    F = Kx * Mx + Kw * Mw;
    scaling = eye(nu) - F * D;
    Cx = -(scaling \ (Kx - F * C));
    Ci = -(scaling \ Ki);
    Dy = -(scaling \ F);
  else
    Cx = -Kx;
    Ci = -Ki;
    Dy = zeros(nu, ny);
  end

  % estimator: xe+ = (A - L C) xe + (B - L D) u + L y
  BLD = B - L * D;
  Aee = A - L * C + BLD * Cx;
  Bey = L + BLD * Dy;

  if hasIntegrator
    if isDiscrete
      Aii = eye(ny);
    else
      Aii = zeros(ny, ny);
    end
    Ar = [Aee, BLD * Ci; zeros(ny, n), Aii];
    Cr = [Cx, Ci];
    if strcmp(dof, '2dof')
      % inputs [r; y]
      Br = [zeros(n, ny), Bey; integratorGain * eye(ny), -integratorGain * eye(ny)];
      Dr = [zeros(nu, ny), Dy];
    else
      % input e = r - y
      Br = [-Bey; integratorGain * eye(ny)];
      Dr = -Dy;
    end
  else
    Ar = Aee;
    Br = Bey;
    Cr = Cx;
    Dr = Dy;
  end

  if isDiscrete
    reg = ss(Ar, Br, Cr, Dr, Ts);
  else
    reg = ss(Ar, Br, Cr, Dr);
  end
  reg.TimeUnit = sys.TimeUnit;

  varargout{1} = reg;
  if nargout > 1
    info = struct();
    info.Kx = Kx;
    info.Kw = Kw;
    if hasIntegrator
      info.Ki = Ki;
    else
      info.Ki = [];
    end
    info.L = L;
    info.Mx = Mx;
    info.Mw = Mw;
    varargout{2} = info;
  end
end
%=============================================================================
function [QI, dof, useCurrent] = parseOptions(args)
  QI = [];
  dof = '2dof';
  useCurrent = false;
  position = 4;
  for k = 1:numel(args)
    value = args{k};
    if isstring(value) && isscalar(value)
      value = char(value);
    end
    if ischar(value)
      switch lower(value)
        case '1dof'
          dof = '1dof';
        case '2dof'
          dof = '2dof';
        case 'current'
          useCurrent = true;
        otherwise
          error('Nelson:control_system:invalidOption', ...
            'Wrong value for argument #%d: %s expected.', position, '''1dof'', ''2dof'' or ''current''');
      end
    elseif (k == 1) && isnumeric(value)
      QI = value;
    else
      error('Nelson:control_system:invalidOption', ...
        'Wrong value for argument #%d: %s expected.', position, '''1dof'', ''2dof'' or ''current''');
    end
    position = position + 1;
  end
end
%=============================================================================
function Q = checkWeight(Q, expectedSize, position)
  if ~(isnumeric(Q) && isreal(Q))
    error('Nelson:control_system:invalidType', 'Wrong type for argument #%d: %s expected.', position, ...
      'real matrix');
  end
  if ~isequal(size(Q), [expectedSize, expectedSize])
    error('Nelson:control_system:wrongSize', 'Wrong size for argument #%d: %s expected.', position, ...
      sprintf('%d-by-%d matrix', expectedSize, expectedSize));
  end
  Q = double(Q);
  if norm(Q - Q', 1) > 100 * eps * max(1, norm(Q, 1))
    error('Nelson:control_system:wrongValue', 'Wrong value for argument #%d: %s expected.', position, ...
      'symmetric matrix');
  end
  Q = (Q + Q') / 2;
end
%=============================================================================
