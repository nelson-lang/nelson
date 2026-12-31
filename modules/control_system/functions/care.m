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
function varargout = care(varargin)
  % Solves the Continuous-time Algebraic Riccati Equation
  % [X, L, G] = care(A, B, Q)
  % [X, L, G] = care(A, B, Q, R)
  % [X, L, G] = care(A, B, Q, R, S, E)

  narginchk(3, 6);
  nargoutchk(0, 3);

  A = varargin{1};
  B = varargin{2};
  Q = varargin{3};
  mustBeNumeric(A, 1);
  mustBeNumeric(B, 2);
  mustBeNumeric(Q, 3);

  [m, n] = size(B);


  if nargin > 3
    R = varargin{4};
    mustBeNumeric(R, 4);
    if ~issymmetric(R, 0)
      error('Nelson:control_system:wrongValue', 'Wrong value for argument #%d: %s expected.', 4, 'symmetric matrix');
    end
  else
    R = eye(n, n);
  end
  if nargin > 4
    S = varargin{5};
  else
    S = zeros(m, n);
  end
  if nargin > 5
    E = varargin{6};
  else
    E = eye(m, m);
  end
  mustBeNumeric(S, 5);
  mustBeNumeric(E, 6);

  [rA, cA] = size(A);
  if (rA ~= m) || (cA ~= m)
    error('Nelson:control_system:wrongSize', 'Wrong size for argument #%d: %s expected.', 1, 'square matrix');
  end

  if ((size(Q, 1) ~= size(Q, 2)) || (size(R, 1) ~= size(R, 2)))
    error('Nelson:control_system:wrongSize:wrongSizeArgumentsQRSquare', ...
      'Wrong size for arguments: Q, R square matrix expected.');
  end

  if (size(A, 1) ~= m)
    error('Nelson:control_system:wrongSize:wrongSizeArgumentsNNNumberX', ...
      'Wrong size for arguments #%d and #%d: Same number of rows expected.', 1, 2);
  end

  if (size(R, 2) ~= n)
    error('Nelson:control_system:wrongSize:wrongSizeArgumentsNNNumber', ...
      'Wrong size for arguments #%d and #%d: Same number of columns expected.', 2, 4);
  end

  if ~isempty(S) && ((size(S, 1) ~= m) || (size(S, 2) ~= n))
    error('Nelson:control_system:wrongSize:wrongSizeArgumentsNNSize', ...
      'Wrong size for arguments #%d and #%d: Same size expected.', 2, 5);
  end

  if ~isempty(E) && ((size(E, 1) ~= size(A, 1)) || (size(E, 2) ~= size(A, 2)))
    error('Nelson:control_system:wrongSize:wrongSizeArgumentsNNNumberX', ...
      'Wrong size for arguments #%d and #%d: Same number of rows expected.', 1, 6);
  end

  if (size(A, 1) ~= size(Q, 1)) && (size(A, 2) ~= size(Q, 2))
    error('Nelson:control_system:wrongSize:wrongSizeArgumentsNNSize', ...
      'Wrong size for arguments #%d and #%d: Same size expected.', 1, 3);
  end

  mustBeFinite(A, 1);
  mustBeFinite(B, 2);
  mustBeFinite(Q, 3);
  mustBeFinite(R, 4);


  [X, L] = solveRiccati(A, B, Q, R, S, E, false);
  L = sort(L);
  if isempty(E)
    XE = X;
  else
    XE = X * E;
  end
  if isempty(S)
    G = R \ (B' * XE);
  else
    G = R \ (B' * XE + S');
  end
  varargout{1} = X;
  if nargout > 1
    varargout{2} = L;
  end
  if nargout > 2
    varargout{3} = G;
  end
end
