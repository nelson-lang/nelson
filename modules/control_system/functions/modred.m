%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = modred(varargin)
  % Model order reduction by elimination of states
  % rsys = modred(sys, elim)
  % rsys = modred(sys, elim, 'matchdc')
  % rsys = modred(sys, elim, 'truncate')

  narginchk(2, 3);
  nargoutchk(0, 1);

  sys = varargin{1};
  if ~isa(sys, 'ss')
    error('Nelson:control_system:invalidType', '%s expected.', 'State-space model');
  end
  method = 'matchdc';
  if nargin > 2
    method = parseMethod(varargin{3});
  end

  A = sys.A;
  B = sys.B;
  C = sys.C;
  D = sys.D;
  n = size(A, 1);
  elim = parseStatesToEliminate(varargin{2}, n);

  if ~any(elim)
    varargout{1} = sys;
    return
  end
  if ~isempty(sys.E) && ~isequal(sys.E, eye(n))
    error('Nelson:control_system:descriptorNotSupported', 'Descriptor state-space models are not supported.');
  end

  keep = ~elim;
  A11 = A(keep, keep);
  A12 = A(keep, elim);
  A21 = A(elim, keep);
  A22 = A(elim, elim);
  B1 = B(keep, :);
  B2 = B(elim, :);
  C1 = C(:, keep);
  C2 = C(:, elim);

  if strcmp(method, 'truncate')
    Ar = A11;
    Br = B1;
    Cr = C1;
    Dr = D;
  else
    % The eliminated states are replaced by their steady-state value:
    % continuous time: 0 = A21 * x1 + A22 * x2 + B2 * u
    % discrete time:  x2 = A21 * x1 + A22 * x2 + B2 * u
    if isDiscreteTime(sys)
      M = A22 - eye(size(A22, 1));
    else
      M = A22;
    end
    if rcond(M) < eps
      error('Nelson:control_system:singularMatrix', ...
        'Cannot match the DC gain: singular matrix. Use the ''truncate'' method.');
    end
    MA = M \ A21;
    MB = M \ B2;
    Ar = A11 - A12 * MA;
    Br = B1 - A12 * MB;
    Cr = C1 - C2 * MA;
    Dr = D - C2 * MB;
  end

  if any(keep)
    rsys = sys;
    rsys.A = Ar;
    rsys.B = Br;
    rsys.C = Cr;
    rsys.D = Dr;
    if ~isempty(sys.E)
      rsys.E = eye(size(Ar, 1));
    end
    rsys.StateName = reduceStateProperty(sys.StateName, keep);
    rsys.StatePath = reduceStateProperty(sys.StatePath, keep);
    rsys.StateUnit = reduceStateProperty(sys.StateUnit, keep);
  else
    rsys = ss(Dr);
    if isDiscreteTime(sys)
      rsys.Ts = sys.Ts;
    end
    rsys = lti.copyModelMetadata(rsys, sys);
    rsys.InputDelay = sys.InputDelay;
    rsys.OutputDelay = sys.OutputDelay;
  end
  varargout{1} = rsys;
end
%=============================================================================
function res = isDiscreteTime(sys)
  res = (sys.Ts > 0) || (sys.Ts == -1);
end
%=============================================================================
function method = parseMethod(value)
  if isstring(value) && isscalar(value)
    value = char(value);
  end
  if ~(ischar(value) && isrow(value))
    error('Nelson:control_system:invalidMethod', '%s expected.', '''matchdc'' or ''truncate''');
  end
  n = length(value);
  if strncmpi(value, 'matchdc', n) && n <= 7
    method = 'matchdc';
  elseif strncmpi(value, 'truncate', n) && n <= 8
    method = 'truncate';
  else
    error('Nelson:control_system:invalidMethod', '%s expected.', '''matchdc'' or ''truncate''');
  end
end
%=============================================================================
function elim = parseStatesToEliminate(value, n)
  if islogical(value)
    if numel(value) ~= n
      error('Nelson:control_system:wrongSize', 'Wrong size for argument #%d: %s expected.', 2, ...
        'logical vector with as many elements as states');
    end
    elim = reshape(value, 1, []);
    return
  end
  if ~isnumeric(value) || ~isreal(value)
    error('Nelson:control_system:invalidType', 'Wrong type for argument #%d: %s expected.', 2, ...
      'vector of state indices or logical vector');
  end
  indices = double(value(:)');
  if any(indices < 1) || any(indices > n) || any(indices ~= fix(indices))
    error('Nelson:control_system:wrongValue', 'Wrong value for argument #%d: %s expected.', 2, ...
      'valid state indices');
  end
  elim = false(1, n);
  elim(indices) = true;
end
%=============================================================================
function value = reduceStateProperty(value, keep)
  if iscell(value) && (numel(value) == numel(keep))
    value = value(keep);
  end
end
%=============================================================================
