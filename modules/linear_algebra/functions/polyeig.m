%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = polyeig(varargin)
  % e = polyeig(A0, A1, ..., Ap)
  % [X, e] = polyeig(A0, A1, ..., Ap)
  % [X, e, s] = polyeig(A0, A1, ..., Ap)
  % Solves (A0 + lambda * A1 + ... + lambda^p * Ap) * x = 0.
  narginchk(1, Inf);
  nargoutchk(0, 3);
  coefficients = varargin;
  p = nargin - 1;
  n = size(coefficients{1}, 1);
  for k = 1:nargin
    Ak = coefficients{k};
    if ~isfloat(Ak) || ndims(Ak) > 2 || size(Ak, 1) ~= size(Ak, 2)
      error('Nelson:polyeig:squareMatrixExpected', 'Square floating-point matrices expected.');
    end
    if size(Ak, 1) ~= n
      error('Nelson:polyeig:sameSizeExpected', 'Coefficient matrices must have the same size.');
    end
    if issparse(Ak)
      coefficients{k} = full(Ak);
    end
  end

  % Companion linearization A * z = lambda * B * z with z = [x; lambda * x; ...].
  if p == 0
    A = coefficients{1};
    B = eye(n, class(A));
    p = 1;
    coefficients{2} = -B;
  else
    np = n * p;
    A = eye(np, class(coefficients{1}));
    A(1:n, 1:n) = coefficients{1};
    B = zeros(np, class(coefficients{1}));
    if p > 1
      B(n + 1:np, 1:np - n) = eye(np - n);
    end
    for k = 1:p
      B(1:n, (k - 1) * n + (1:n)) = -coefficients{k + 1};
    end
  end
  np = n * p;

  if nargout < 2
    [AA, BB] = qz(A, B);
    varargout{1} = generalizedEigenvalues(AA, BB);
    return
  end
  [AA, BB, Q, Z, V] = qz(A, B);
  e = generalizedEigenvalues(AA, BB);
  X = selectEigenvectors(coefficients, V, e, n, p);
  varargout{1} = X;
  varargout{2} = e;
  if nargout > 2
    varargout{3} = conditionNumbers(coefficients, X, e, n, p);
  end
end
%=============================================================================
function e = generalizedEigenvalues(AA, BB)
  alpha = diag(AA);
  beta = diag(BB);
  e = alpha ./ beta;
  isInfinite = (beta == 0) & (alpha ~= 0);
  e(isInfinite) = Inf;
end
%=============================================================================
function X = selectEigenvectors(coefficients, V, e, n, p)
  % Every block of an eigenvector of the linearization is a multiple of x:
  % the block with the smallest residual is kept, with unit 2-norm.
  np = n * p;
  X = zeros(n, np, class(V));
  best = Inf(1, np);
  for k = 1:p
    Vk = V((k - 1) * n + (1:n), :);
    scale = vecnorm(Vk);
    isUsable = scale > 0;
    Vk(:, isUsable) = Vk(:, isUsable) ./ scale(isUsable);
    residual = vecnorm(polynomialTimes(coefficients, Vk, e, p));
    residual(~isUsable) = Inf;
    residual(isnan(residual)) = realmax;
    isBetter = residual < best;
    X(:, isBetter) = Vk(:, isBetter);
    best(isBetter) = residual(isBetter);
  end
end
%=============================================================================
function R = polynomialTimes(coefficients, V, e, p)
  % Column j of R is P(e(j)) * V(:, j), scaled by max(1, abs(e(j)))^p.
  lambda = reshape(e, 1, []);
  isSmall = abs(lambda) <= 1;
  R = zeros(size(V), class(V));
  if any(isSmall)
    S = coefficients{p + 1} * V(:, isSmall);
    for k = p:-1:1
      S = S .* lambda(isSmall) + coefficients{k} * V(:, isSmall);
    end
    R(:, isSmall) = S;
  end
  if any(~isSmall)
    mu = 1 ./ lambda(~isSmall);
    S = coefficients{1} * V(:, ~isSmall);
    for k = 2:p + 1
      S = S .* mu + coefficients{k} * V(:, ~isSmall);
    end
    R(:, ~isSmall) = S;
  end
end
%=============================================================================
function s = conditionNumbers(coefficients, X, e, n, p)
  % Homogeneous (projective) condition number of each eigenvalue, the
  % eigenvalue written as a / b and the coefficients measured by their
  % Frobenius norm (Dedieu and Tisseur).
  np = numel(e);
  outClass = class(X);
  rcondP = rcond(coefficients{p + 1});
  rcond0 = rcond(coefficients{1});
  if max(rcondP, rcond0) <= eps
    error('Nelson:polyeig:nonSingularCoeffMatrix', ...
      'At least one of the first and last coefficient matrices must be nonsingular.');
  end
  E = reshape(e, [], 1);
  % recover the left eigenvectors from the right ones through the better
  % conditioned extreme coefficient
  if rcondP >= rcond0
    V = coefficients{p + 1};
    E1 = E;
  else
    V = coefficients{1};
    E1 = 1 ./ E;
  end
  Y = zeros(np, np, outClass);
  Y(1:n, :) = X;
  for i = 2:p
    idx = (i - 1) * n;
    Y(idx + 1:idx + n, :) = X .* (E1 .^ (i - 1)).';
  end
  Bsel = zeros(np, n, outClass);
  Bsel(np - n + 1:(np + 1):end) = 1;
  Y = (Y \ Bsel) / V;
  for i = 1:np
    Y(i, :) = Y(i, :) / norm(Y(i, :));
  end
  % eigenvalues as a / b, with a / b = Inf represented by b = 0
  a = E;
  b = ones(np, 1, outClass);
  k = isinf(a);
  a(k) = 1;
  b(k) = 0;
  nu = zeros(p + 1, 1);
  for i = 1:p + 1
    nu(i) = norm(coefficients{i}, 'fro');
  end
  s = zeros(np, 1, class(real(X)));
  for j = 1:np
    ab = (a(j) .^ (0:p - 1)) .* (b(j) .^ (p - 1:-1:0));
    Da = ab(1) * coefficients{2};
    Db = p * ab(1) * coefficients{1};
    for k = 2:p
      Da = Da + k * ab(k) * coefficients{k + 1};
      Db = Db + (p - k + 1) * ab(k) * coefficients{k};
    end
    nab = norm((a(j) .^ (0:p)) .* (b(j) .^ (p:-1:0)) .* nu.');
    s(j) = nab / abs(Y(j, :) * (conj(b(j)) * Da - conj(a(j)) * Db) * X(:, j));
  end
end
%=============================================================================
