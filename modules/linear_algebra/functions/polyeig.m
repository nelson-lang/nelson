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
  if nargout < 3
    [AA, BB, Q, Z, V] = qz(A, B);
    W = [];
  else
    [AA, BB, Q, Z, V, W] = qz(A, B);
  end
  e = generalizedEigenvalues(AA, BB);
  X = selectEigenvectors(coefficients, V, e, n, p);
  varargout{1} = X;
  varargout{2} = e;
  if nargout > 2
    varargout{3} = conditionNumbers(coefficients, X, W(1:n, :), e, p);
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
function s = conditionNumbers(coefficients, X, Y, e, p)
  % Normwise condition number of each eigenvalue, the coefficients being
  % measured by their 2-norm: with y the left eigenvector,
  % s = (sum(abs(lambda)^k * norm(Ak)) * norm(x) * norm(y)) / (abs(lambda) * abs(y' * P'(lambda) * x)).
  np = numel(e);
  lambda = reshape(e, 1, []);
  weights = zeros(1, p + 1);
  for k = 1:p + 1
    weights(k) = norm(coefficients{k});
  end
  isSmall = abs(lambda) <= 1;
  % Work with mu = 1 / lambda for the large eigenvalues: the reversed
  % polynomial has the same condition numbers.
  variable = lambda;
  variable(~isSmall) = 1 ./ lambda(~isSmall);
  s = zeros(np, 1, class(real(X)));
  for group = 1:2
    if group == 1
      columns = find(isSmall);
      ordered = coefficients;
      orderedWeights = weights;
    else
      columns = find(~isSmall);
      ordered = coefficients(end:-1:1);
      orderedWeights = weights(end:-1:1);
    end
    if isempty(columns)
      continue
    end
    z = variable(columns);
    Xg = X(:, columns);
    Yg = Y(:, columns);
    % derivative of the polynomial applied to the right eigenvectors
    D = p * (ordered{p + 1} * Xg);
    for k = p:-1:2
      D = D .* z + (k - 1) * (ordered{k} * Xg);
    end
    total = orderedWeights(p + 1) * ones(1, numel(columns));
    for k = p:-1:1
      total = total .* abs(z) + orderedWeights(k);
    end
    denominator = abs(z) .* abs(sum(conj(Yg) .* D, 1));
    s(columns) = (total .* vecnorm(Xg) .* vecnorm(Yg) ./ denominator).';
  end
end
%=============================================================================
