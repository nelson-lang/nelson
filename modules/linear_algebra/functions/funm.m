%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = funm(varargin)
  % F = funm(A, fun)
  % F = funm(A, fun, options)
  % F = funm(A, fun, options, p1, p2, ...)
  % [F, exitflag] = funm(...)
  % [F, exitflag, output] = funm(...)
  % Schur-Parlett evaluation of a general matrix function: the Schur form is
  % reordered into blocks of close eigenvalues, the function of each diagonal
  % block comes from a Taylor series and the other blocks from the Parlett
  % recurrence (P. I. Davies and N. J. Higham, SIAM J. Matrix Anal. Appl., 2003).
  narginchk(2, Inf);
  nargoutchk(0, 3);
  A = varargin{1};
  fun = varargin{2};
  options = struct();
  if nargin > 2 && ~isempty(varargin{3})
    options = varargin{3};
    if ~isstruct(options) || ~isscalar(options)
      error('Nelson:funm:invalidOptions', 'Options must be a scalar structure.');
    end
  end
  extra = varargin(4:end);

  if ~isfloat(A) || ndims(A) > 2 || size(A, 1) ~= size(A, 2)
    error('Nelson:linear_algebra:squareMatrixExpected', '%s expected.', 'Square matrix');
  end
  if issparse(A)
    A = full(A);
  end
  if ischar(fun) || (isstring(fun) && isscalar(fun))
    fun = str2func(char(fun));
  end
  if ~isa(fun, 'function_handle')
    error('Nelson:funm:invalidFunction', 'Second input argument must be a function handle.');
  end

  display = lower(char(getOption(options, 'Display', 'off')));
  if ~any(strcmp(display, {'off', 'on', 'verbose'}))
    error('Nelson:funm:invalidDisplay', 'Display must be ''off'', ''on'' or ''verbose''.');
  end
  blockTolerance = getOption(options, 'TolBlk', 0.1);
  taylorTolerance = getOption(options, 'TolTay', eps(class(A)));
  maxTerms = getOption(options, 'MaxTerms', 250);
  maxSqrt = getOption(options, 'MaxSqrt', 100);
  order = getOption(options, 'Ord', []);

  [derivative, isLogarithm] = derivativeFunction(fun, extra);
  n = size(A, 1);
  exitflag = 0;
  output = struct('terms', [], 'ind', {{}}, 'ord', [], 'T', []);

  if n == 0
    F = A;
  elseif isdiag(A)
    F = diag(scalarFunction(derivative, isLogarithm, diag(A)));
    output.terms = ones(1, n);
    output.ind = num2cell(1:n);
    output.ord = 1:n;
    output.T = A;
  else
    [U, T] = schur(A, 'complex');
    if isdiag(T)
      % normal matrix: the Schur form is diagonal
      F = U * diag(scalarFunction(derivative, isLogarithm, diag(T))) * U';
      output.terms = ones(1, n);
      output.ind = num2cell(1:n);
      output.ord = 1:n;
      output.T = T;
    else
      if isempty(order)
        order = blockOrdering(diag(T), blockTolerance);
      else
        if ~isnumeric(order) || numel(order) ~= n
          error('Nelson:funm:invalidOrd', 'Ord must be a vector with one element per eigenvalue.');
        end
        order = reshape(double(order), 1, []);
      end
      [order, indices] = contiguousBlocks(order);
      if ~issorted(order, 'descend')
        [U, T] = ordschur(U, T, order);
      end
      numberOfBlocks = numel(indices);
      blockSizes = cellfun(@numel, indices);
      terms = ones(1, numberOfBlocks);
      % function of the diagonal blocks: all the scalar blocks at once
      F = zeros(n, class(T));
      isScalarBlock = (blockSizes == 1);
      if any(isScalarBlock)
        position = [indices{isScalarBlock}];
        F((position - 1) * n + position) = scalarFunction(derivative, isLogarithm, T((position - 1) * n + position));
        if isLogarithm
          terms(isScalarBlock) = 0;
        end
      end
      for col = find(~isScalarBlock)
        j = indices{col};
        if isLogarithm
          [F(j, j), terms(col), blockFlag] = blockLogarithm(T(j, j), maxSqrt);
        else
          [F(j, j), terms(col), blockFlag] = blockTaylor(derivative, T(j, j), taylorTolerance, maxTerms);
        end
        exitflag = max(exitflag, blockFlag);
      end
      % blocks above the diagonal: one Sylvester equation each
      F = nelson.math.internal.parlett(T, F, blockSizes);
      F = U * F * U';
      output.terms = terms;
      output.ind = indices;
      output.ord = order;
      output.T = T;
      if ~strcmp(display, 'off')
        showBlocks(indices, terms, isLogarithm, strcmp(display, 'verbose'));
      end
    end
  end
  if isreal(A) && ~isreal(F) && norm(imag(F), 1) <= 10 * n * eps(class(F)) * norm(F, 1)
    F = real(F);
  end
  if exitflag ~= 0 && nargout < 2
    if isLogarithm
      warning('Nelson:funm:tooManySquareRoots', 'Too many square roots were required: the result may be inaccurate.');
    else
      warning('Nelson:funm:taylorNotConverged', 'A Taylor series did not converge: the result may be inaccurate.');
    end
  end
  varargout{1} = F;
  if nargout > 1
    varargout{2} = exitflag;
  end
  if nargout > 2
    varargout{3} = output;
  end
end
%=============================================================================
function value = getOption(options, name, default)
  value = default;
  if isfield(options, name) && ~isempty(options.(name))
    value = options.(name);
  end
end
%=============================================================================
function [derivative, isLogarithm] = derivativeFunction(fun, extra)
  % derivative(x, k) returns the k-th derivative of the function at x.
  isLogarithm = false;
  switch func2str(fun)
    case 'exp'
      derivative = @(x, k) exp(x);
    case 'sin'
      derivative = @(x, k) sin(x + k * pi / 2);
    case 'cos'
      derivative = @(x, k) cos(x + k * pi / 2);
    case 'sinh'
      derivative = @(x, k) hyperbolicDerivative(x, k, true);
    case 'cosh'
      derivative = @(x, k) hyperbolicDerivative(x, k, false);
    case 'log'
      isLogarithm = true;
      derivative = @(x, k) logarithmDerivative(x, k);
    otherwise
      if isempty(extra)
        derivative = fun;
      else
        derivative = @(x, k) fun(x, k, extra{:});
      end
  end
end
%=============================================================================
function y = hyperbolicDerivative(x, k, isSine)
  if xor(isSine, mod(k, 2) == 1)
    y = sinh(x);
  else
    y = cosh(x);
  end
end
%=============================================================================
function y = logarithmDerivative(x, k)
  if k == 0
    y = log(x);
  else
    y = (-1) ^ (k - 1) * gamma(k) ./ (x .^ k);
  end
end
%=============================================================================
function y = scalarFunction(derivative, isLogarithm, x)
  if isLogarithm
    y = log(x);
  else
    y = derivative(x, 0);
    y = reshape(y, size(x));
  end
end
%=============================================================================
function order = blockOrdering(lambda, delta)
  % Eigenvalues closer than delta, directly or through a chain of close
  % eigenvalues, go to the same block. The blocks are then ordered by the
  % mean position of their eigenvalues so that few swaps are needed.
  n = numel(lambda);
  lambda = reshape(lambda, 1, n);
  % block(i) is the smallest index of the eigenvalues chained to lambda(i)
  block = 1:n;
  for i = 1:n - 1
    neighbors = i + find(abs(lambda(i + 1:n) - lambda(i)) <= delta);
    for j = neighbors
      if block(i) ~= block(j)
        kept = min(block(i), block(j));
        merged = max(block(i), block(j));
        block(block == merged) = kept;
      end
    end
  end
  [~, ~, block] = unique(block);
  block = reshape(block, 1, n);
  numberOfBlocks = max(block);
  position = accumarray(block.', (1:n).') ./ accumarray(block.', 1);
  position = reshape(position, 1, numberOfBlocks);
  [~, byPosition] = sort(position);
  rank = zeros(1, numberOfBlocks);
  rank(byPosition) = 1:numberOfBlocks;
  % the highest cluster index is moved first by ordschur
  order = numberOfBlocks + 1 - rank(block);
end
%=============================================================================
function [order, indices] = contiguousBlocks(order)
  % Index ranges of the blocks once the Schur form is reordered: the
  % clusters appear by decreasing index, each one keeping its inner order.
  levels = sort(unique(order), 'descend');
  indices = cell(1, numel(levels));
  first = 1;
  for k = 1:numel(levels)
    count = sum(order == levels(k));
    indices{k} = first:first + count - 1;
    first = first + count;
  end
end
%=============================================================================
function [F, terms, exitflag] = blockTaylor(derivative, T, tolerance, maxTerms)
  % Taylor series of the function about the mean of the eigenvalues of an
  % upper triangular block, with the truncation test of Davies and Higham.
  m = size(T, 1);
  exitflag = 0;
  if m == 1
    F = derivative(T, 0);
    terms = 1;
    return
  end
  lambda = diag(T);
  sigma = sum(lambda) / m;
  M = T - sigma * eye(m, class(T));
  % bound on the powers of the nilpotent part
  N = abs(triu(T, 1));
  mu = norm((eye(m, class(N)) - N) \ ones(m, 1, class(N)), Inf);
  F = derivative(sigma, 0) * eye(m, class(T));
  P = M;
  maxDerivative = NaN(1, maxTerms + m);
  terms = maxTerms;
  exitflag = 1;
  for s = 1:maxTerms
    increment = derivative(sigma, s) * P;
    F = F + increment;
    P = P * M / (s + 1);
    normF = norm(F, 'fro');
    if norm(increment, 'fro') <= tolerance * normF
      % the remaining terms are bounded with the derivatives at the eigenvalues
      delta = 0;
      factorialR = 1;
      for r = 0:m - 1
        index = s + r + 1;
        if isnan(maxDerivative(index))
          maxDerivative(index) = max(abs(derivative(lambda, s + r)));
        end
        if r > 0
          factorialR = factorialR * r;
        end
        delta = max(delta, maxDerivative(index) / factorialR);
      end
      if mu * delta * norm(P, 'fro') <= tolerance * normF
        terms = s + 1;
        exitflag = 0;
        break
      end
    end
  end
end
%=============================================================================
function [F, numberOfRoots, exitflag] = blockLogarithm(T, maxSqrt)
  % Inverse scaling and squaring: square roots bring the block close to the
  % identity, where a Gauss-Legendre quadrature of
  % log(I + X) = integral over [0, 1] of X * inv(I + t * X) is accurate.
  m = size(T, 1);
  exitflag = 0;
  numberOfRoots = 0;
  if m == 1
    F = log(T);
    return
  end
  I = eye(m, class(T));
  R = T;
  while norm(R - I, 1) > 0.25
    if numberOfRoots >= maxSqrt
      exitflag = 1;
      break
    end
    R = sqrtm(R);
    numberOfRoots = numberOfRoots + 1;
  end
  X = R - I;
  [nodes, weights] = gaussLegendre(16);
  F = zeros(m, class(T));
  for k = 1:numel(nodes)
    F = F + weights(k) * ((I + nodes(k) * X) \ X);
  end
  F = F * 2 ^ numberOfRoots;
end
%=============================================================================
function [nodes, weights] = gaussLegendre(count)
  % Nodes and weights on [0, 1] from the eigenvalues of the Jacobi matrix.
  k = 1:count - 1;
  offDiagonal = k ./ sqrt(4 * k .^ 2 - 1);
  J = diag(offDiagonal, 1) + diag(offDiagonal, -1);
  [V, D] = eig(J);
  [nodes, index] = sort(diag(D));
  weights = 2 * V(1, index) .^ 2;
  nodes = (nodes.' + 1) / 2;
  weights = weights / 2;
end
%=============================================================================
function showBlocks(indices, terms, isLogarithm, isVerbose)
  if isLogarithm
    label = 'square roots';
  else
    label = 'Taylor terms';
  end
  fprintf('funm: %d block(s).\n', numel(indices));
  if isVerbose
    for k = 1:numel(indices)
      fprintf('  block %d: size %d, %d %s\n', k, numel(indices{k}), terms(k), label);
    end
  end
end
%=============================================================================
