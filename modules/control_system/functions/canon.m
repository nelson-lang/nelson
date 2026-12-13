%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = canon(varargin)
  % Canonical state-space realization
  % csys = canon(sys)
  % csys = canon(sys, type)
  % csys = canon(sys, 'modal', condt)
  % [csys, T] = canon(...)
  % type is 'modal' (default) or 'companion'. The states of csys are xc = T * x.

  narginchk(1, 3);
  nargoutchk(0, 2);

  sys = varargin{1};
  if ~islti(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end
  type = 'modal';
  if nargin > 1
    type = parseType(varargin{2});
  end
  condt = 1e8;
  if nargin > 2
    condt = varargin{3};
    mustBeNumeric(condt, 3);
    mustBeNonempty(condt, 3);
    mustBeScalarOrEmpty(condt, 3);
    mustBeReal(condt, 3);
    if ~(condt >= 1)
      error('Nelson:control_system:wrongValue', 'Wrong value for argument #%d: %s expected.', 3, ...
        'real scalar greater than or equal to 1');
    end
    condt = double(condt);
  end

  wasStateSpace = isa(sys, 'ss');
  if ~wasStateSpace
    sys = ss(sys);
  end
  n = size(sys.A, 1);
  if ~isempty(sys.E) && ~isequal(sys.E, eye(n))
    error('Nelson:control_system:descriptorNotSupported', 'Descriptor state-space models are not supported.');
  end

  if n == 0
    varargout{1} = sys;
    if nargout > 1
      varargout{2} = [];
    end
    return
  end

  if strcmp(type, 'modal')
    [Ac, Ti] = modalForm(sys.A, condt);
    Bc = Ti \ sys.B;
  else
    [Ac, Bc, Ti] = companionForm(sys.A, sys.B);
  end
  Cc = sys.C * Ti;

  csys = sys;
  csys.A = Ac;
  csys.B = Bc;
  csys.C = Cc;
  varargout{1} = csys;
  if nargout > 1
    if wasStateSpace
      varargout{2} = inv(Ti);
    else
      varargout{2} = [];
    end
  end
end
%=============================================================================
function type = parseType(value)
  if isstring(value) && isscalar(value)
    value = char(value);
  end
  n = length(value);
  if ~(ischar(value) && isrow(value)) || (n == 0)
    error('Nelson:control_system:invalidType', '%s expected.', '''modal'' or ''companion''');
  end
  if strncmpi(value, 'modal', n) && n <= 5
    type = 'modal';
  elseif strncmpi(value, 'companion', n) && n <= 9
    type = 'companion';
  else
    error('Nelson:control_system:invalidType', '%s expected.', '''modal'' or ''companion''');
  end
end
%=============================================================================
function [Ac, Ti] = modalForm(A, condt)
  % Block diagonal form: Ac = Ti \ A * Ti, with 1-by-1 blocks for real
  % eigenvalues and 2-by-2 blocks [sigma, omega; -omega, sigma] for complex pairs.
  n = size(A, 1);
  if ~isreal(A)
    [Ti, Ac] = eig(A);
    if cond(Ti) > condt
      error('Nelson:control_system:modalFormNotAvailable', ...
        'Modal form cannot be computed within the condition number bound.');
    end
    return
  end
  if ismodule('slicot')
    [U, S] = schur(A, 'real');
    [Ac, Ti, ~, ~, ~, ~, info] = slicot_mb03rd('U', 'S', condt, S, U, 0);
    if info(1) ~= 0
      error('Nelson:control_system:slicotMb03rdError', 'slicot_mb03rd returned info = %d', info(1));
    end
    % remove the rounding residues left under the quasi-triangular blocks
    Ac = triu(Ac, -1);
  else
    [V, L] = eig(A);
    [Ti, Ac] = cdf2rdf(V, L);
    if cond(Ti) > condt
      error('Nelson:control_system:modalFormNotAvailable', ...
        'Modal form cannot be computed within the condition number bound.');
    end
  end
  % normalize every 2-by-2 block with complex eigenvalues
  k = 1;
  while k < n
    if Ac(k + 1, k) ~= 0
      block = Ac(k:k + 1, k:k + 1);
      W = complexBlockBasis(block);
      if ~isempty(W)
        idx = k:k + 1;
        Ac(:, idx) = Ac(:, idx) * W;
        Ac(idx, :) = W \ Ac(idx, :);
        Ti(:, idx) = Ti(:, idx) * W;
        sigma = (Ac(k, k) + Ac(k + 1, k + 1)) / 2;
        omega = (Ac(k, k + 1) - Ac(k + 1, k)) / 2;
        Ac(idx, idx) = [sigma, omega; -omega, sigma];
      end
      k = k + 2;
    else
      k = k + 1;
    end
  end
end
%=============================================================================
function W = complexBlockBasis(block)
  % Real basis W such that W \ block * W = [sigma, omega; -omega, sigma], omega > 0.
  W = [];
  [V, L] = eig(block);
  lambda = diag(L);
  if all(imag(lambda) == 0)
    return
  end
  if imag(lambda(1)) > 0
    v = V(:, 1);
  else
    v = V(:, 2);
  end
  vr = real(v);
  vi = imag(v);
  % rotate the eigenvector so that its real and imaginary parts are orthogonal
  phi = 0.5 * atan2(-2 * (vr' * vi), (vr' * vr) - (vi' * vi));
  v = v * exp(1i * phi);
  W = [real(v), imag(v)];
end
%=============================================================================
function [Ac, Bc, Ti] = companionForm(A, B)
  % Ti is the controllability matrix of the first input: the characteristic
  % polynomial appears in the last column of Ac = Ti \ A * Ti.
  n = size(A, 1);
  if isempty(B)
    error('Nelson:control_system:notControllable', ...
      'The system must be controllable from the first input.');
  end
  b = B(:, 1);
  Ti = zeros(n, n);
  Ti(:, 1) = b;
  for k = 2:n
    Ti(:, k) = A * Ti(:, k - 1);
  end
  if rank(Ti) < n
    error('Nelson:control_system:notControllable', ...
      'The system must be controllable from the first input.');
  end
  lastColumn = Ti \ (A * Ti(:, n));
  Ac = [zeros(1, n - 1); eye(n - 1)];
  Ac = [Ac, lastColumn];
  Bc = Ti \ B;
  Bc(:, 1) = [1; zeros(n - 1, 1)];
end
%=============================================================================
