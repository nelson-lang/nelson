%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function F = expmv(A, b, t)
  % F = expmv(A, b)
  % F = expmv(A, b, t)
  % F = expmv(A, b, tvals)
  % Action of the matrix exponential, expm(t * A) * b, without forming
  % expm(t * A): scaled truncated Taylor series whose degree and scaling
  % come from a backward error bound (A. H. Al-Mohy and N. J. Higham,
  % SIAM J. Sci. Comput., 2011).
  narginchk(2, 3);
  nargoutchk(0, 1);
  if nargin < 3
    t = 1;
  end
  isHandle = isa(A, 'function_handle');
  if ~isfloat(b) || ndims(b) > 2 || size(b, 2) ~= 1 || issparse(b)
    error('Nelson:expmv:columnVectorExpected', 'Second input argument must be a full column vector of floating-point values.');
  end
  n = size(b, 1);
  if ~isHandle && (~isfloat(A) || ndims(A) > 2 || size(A, 1) ~= size(A, 2))
    error('Nelson:expmv:squareMatrixExpected', 'First input argument must be a square floating-point matrix or a function handle.');
  end
  if ~isHandle && size(A, 1) ~= n
    error('Nelson:expmv:sizeMismatch', 'Second input argument must have as many rows as the first one.');
  end
  if ~isfloat(t) || ~isreal(t) || ~isvector(t) || issparse(t)
    error('Nelson:expmv:realVectorExpected', 'Third input argument must be a real scalar or a real vector.');
  end
  isSingle = isa(b, 'single') || isa(t, 'single') || (~isHandle && isa(A, 'single'));
  if isSingle
    valueClass = 'single';
  else
    valueClass = 'double';
  end
  t = double(reshape(t, 1, []));
  b = cast(b, valueClass);
  count = numel(t);
  if n == 0
    F = zeros(0, count, valueClass);
    return
  end

  % Shift by the mean of the eigenvalues: it reduces the norm, and
  % expm(t * A) * b = exp(t * mu) * expm(t * (A - mu * I)) * b.
  problem = struct();
  problem.isHandle = isHandle;
  problem.n = n;
  problem.valueClass = valueClass;
  problem.tolerance = eps(valueClass) / 2;
  problem.theta = truncationThresholds(isSingle);
  problem.alpha = [];
  if isHandle
    problem.mu = 0;
    problem.A = A;
    problem.isReal = logical(A("real", b));
    problem.normA = powerOneNorm(problem, 1);
  else
    mu = full(sum(diag(A))) / n;
    if ~isfinite(mu)
      mu = 0;
    end
    if issparse(A)
      A = A - mu * speye(n);
    else
      A = A - mu * eye(n, class(A));
    end
    problem.mu = mu;
    problem.A = A;
    problem.isReal = isreal(A);
    problem.normA = full(max(sum(abs(A), 1)));
  end

  if count == 1
    [F, problem] = actionAt(problem, b, t);
    return
  end
  F = zeros(n, count, valueClass);
  isUniform = false;
  if all(isfinite(t))
    [isUniform, step] = isuniform(t);
    isUniform = isUniform && step ~= 0;
  end
  if isUniform
    F = actionOnGrid(problem, b, t);
  else
    for k = 1:count
      [column, problem] = actionAt(problem, b, t(k));
      F(:, k) = column;
    end
  end
end
%=============================================================================
function Y = applyMatrix(problem, X)
  if problem.isHandle
    Y = problem.A("notransp", X);
  else
    Y = problem.A * X;
  end
end
%=============================================================================
function Y = applyTranspose(problem, X)
  if problem.isHandle
    Y = problem.A("transp", X);
  else
    Y = problem.A' * X;
  end
end
%=============================================================================
function [F, problem] = actionAt(problem, b, t)
  % expm(t * A) * b for one value of t.
  [m, s, problem] = selectDegree(problem, abs(t));
  if isnan(m)
    F = NaN(size(b), problem.valueClass);
    return
  end
  F = taylorSteps(problem, b, t, m, s);
end
%=============================================================================
function F = taylorSteps(problem, b, t, m, s)
  % s steps of length t / s, each one a Taylor series of degree at most m.
  F = b;
  B = b;
  eta = exp(t * problem.mu / s);
  for step = 1:s
    c1 = norm(B, Inf);
    for j = 1:m
      B = (t / (s * j)) * applyMatrix(problem, B);
      c2 = norm(B, Inf);
      F = F + B;
      if c1 + c2 <= problem.tolerance * norm(F, Inf)
        break
      end
      c1 = c2;
    end
    F = eta * F;
    B = F;
  end
end
%=============================================================================
function F = actionOnGrid(problem, b, t)
  % Equally spaced values t(1) + k * h: the Taylor terms computed at the
  % start of a group of grid points give every point of the group.
  count = numel(t);
  n = problem.n;
  q = count - 1;
  h = (t(count) - t(1)) / q;
  F = zeros(n, count, problem.valueClass);
  [Z, problem] = actionAt(problem, b, t(1));
  F(:, 1) = Z;
  [m, s, problem] = selectDegree(problem, abs(t(count) - t(1)));
  if isnan(m)
    F(:, 2:count) = NaN;
    return
  end
  if q <= s
    % each grid step needs several Taylor steps
    perStep = ceil(s / q);
    for k = 1:q
      Z = taylorSteps(problem, Z, h, m, perStep);
      F(:, k + 1) = Z;
    end
    return
  end
  % a group of d grid steps is not longer than one Taylor step
  d = floor(q / s);
  first = 0;
  while first < q
    d = min(d, q - first);
    span = d * h;
    % K(:, p + 1) = (span * A)^p * Z / factorial(p)
    K = zeros(n, m + 1, problem.valueClass);
    K(:, 1) = Z;
    total = Z;
    c1 = norm(Z, Inf);
    used = m;
    for p = 1:m
      K(:, p + 1) = (span / p) * applyMatrix(problem, K(:, p));
      c2 = norm(K(:, p + 1), Inf);
      total = total + K(:, p + 1);
      if c1 + c2 <= problem.tolerance * norm(total, Inf)
        used = p;
        break
      end
      c1 = c2;
    end
    k = 1:d;
    weights = (k / d) .^ ((0:used).');
    group = K(:, 1:used + 1) * cast(weights, problem.valueClass);
    group = group .* cast(exp(k * h * problem.mu), problem.valueClass);
    F(:, first + 1 + k) = group;
    Z = group(:, d);
    first = first + d;
  end
end
%=============================================================================
function [m, s, problem] = selectDegree(problem, scale)
  % Degree m and number of steps s minimizing the number of matrix-vector
  % products m * s for expm(scale * A), scale >= 0. m is NaN when the norm
  % is not finite.
  maxDegree = 55;
  maxPower = 8;
  theta = problem.theta;
  normA = scale * problem.normA;
  if ~isfinite(normA)
    m = NaN;
    s = NaN;
    return
  end
  if normA == 0
    m = 0;
    s = 1;
    return
  end
  if normA <= 4 * theta(maxDegree) * maxPower * (maxPower + 3) / maxDegree
    % the norm is small enough: estimating norms of powers would cost more
    cost = (1:maxDegree) .* ceil(normA ./ theta);
  else
    if isempty(problem.alpha)
      problem.alpha = powerNormBounds(problem, maxPower);
    end
    cost = Inf(1, maxDegree);
    for p = 2:maxPower
      degrees = p * (p - 1) - 1:maxDegree;
      candidate = degrees .* ceil(scale * problem.alpha(p - 1) ./ theta(degrees));
      cost(degrees) = min(cost(degrees), candidate);
    end
  end
  [best, m] = min(cost);
  if ~isfinite(best)
    m = NaN;
    s = NaN;
    return
  end
  s = max(best / m, 1);
end
%=============================================================================
function alpha = powerNormBounds(problem, maxPower)
  % alpha(p - 1) = max(d(p), d(p + 1)) with d(p) = norm(A^p, 1)^(1 / p),
  % p = 2, ..., maxPower.
  d = zeros(1, maxPower + 1);
  if ~problem.isHandle && ~issparse(problem.A) && problem.n <= 40
    % small full matrix: the powers are cheaper than their estimates
    P = problem.A;
    for p = 2:maxPower + 1
      P = P * problem.A;
      d(p) = norm(P, 1) ^ (1 / p);
    end
  else
    for p = 2:maxPower + 1
      d(p) = double(powerOneNorm(problem, p)) ^ (1 / p);
    end
  end
  alpha = max(d(2:maxPower), d(3:maxPower + 1));
end
%=============================================================================
function estimate = powerOneNorm(problem, p)
  % Estimate of norm(A^p, 1) from products with A and A' only: block
  % 1-norm power method with two columns (N. J. Higham and F. Tisseur,
  % SIAM J. Matrix Anal. Appl., 2000), started from fixed vectors so that
  % the result is reproducible.
  n = problem.n;
  columns = min(2, n);
  X = ones(n, columns, problem.valueClass) / n;
  if columns > 1
    alternating = (1 - 2 * mod((0:n - 1).', 2)) .* (1 + (0:n - 1).' / (n - 1));
    X(:, 2) = alternating / sum(abs(alternating));
  end
  estimate = 0;
  visited = [];
  current = [];
  bestIndex = 0;
  S = zeros(n, columns);
  for iteration = 1:5
    Y = X;
    for k = 1:p
      Y = applyMatrix(problem, Y);
    end
    [candidate, j] = max(sum(abs(Y), 1));
    candidate = double(candidate);
    if isnan(candidate)
      estimate = NaN;
      return
    end
    if iteration > 1 && candidate <= estimate
      break
    end
    estimate = candidate;
    if ~isempty(current)
      bestIndex = current(j);
    end
    previous = S;
    S = Y ./ abs(Y);
    S(Y == 0) = 1;
    if problem.isReal && isreal(S) && iteration > 1 && size(previous, 2) > 0
      % stop when every sign vector is parallel to a previous one
      if all(max(abs(previous' * S), [], 1) == n)
        break
      end
    end
    Z = S;
    for k = 1:p
      Z = applyTranspose(problem, Z);
    end
    h = max(abs(Z), [], 2);
    if bestIndex > 0 && max(h) == h(bestIndex)
      break
    end
    [~, order] = sort(h, 'descend');
    order = order(~ismember(order, visited));
    if isempty(order)
      break
    end
    current = order(1:min(columns, numel(order)));
    current = reshape(current, 1, []);
    visited = [visited, current];
    X = zeros(n, numel(current), problem.valueClass);
    X(current + (0:numel(current) - 1) * n) = 1;
  end
end
%=============================================================================
function theta = truncationThresholds(isSingle)
  % theta(m) is the largest norm for which the Taylor polynomial of degree
  % m of the exponential has a relative backward error below the unit
  % roundoff: sum(abs(c(k)) * theta^(k - 1)) = u, where the c(k) are the
  % coefficients of the series of log(exp(-x) * T_m(x)).
  if isSingle
    theta = [ ...
      1.192092800768788e-07, 5.978858893805234e-04, 1.123386473528671e-02, 5.116619363445086e-02, ...
      1.308487164599470e-01, 2.495289322846698e-01, 4.014582423510480e-01, 5.800524627688768e-01, ...
      7.795113374358031e-01, 9.951840790004457e-01, 1.223479542424143e+00, 1.461661507209034e+00, ...
      1.707648529608701e+00, 1.959850585959898e+00, 2.217044394974721e+00, 2.478280877521971e+00, ...
      2.742817112698780e+00, 3.010066362817634e+00, 3.279561212635997e+00, 3.550926214706495e+00, ...
      3.823857425450966e+00, 4.098106972191506e+00, 4.373471311840500e+00, 4.649782224100758e+00, ...
      4.926899843755911e+00, 5.204707228012360e+00, 5.483106087658634e+00, 5.762013408447769e+00, ...
      6.041358758192571e+00, 6.321082126301961e+00, 6.601132179501162e+00, 6.881464845209718e+00, ...
      7.162042154487760e+00, 7.442831291936598e+00, 7.723803811553991e+00, 8.004934986436286e+00, ...
      8.286203267002165e+00, 8.567589827662577e+00, 8.849078185923950e+00, 9.130653881090101e+00, ...
      9.412304202219415e+00, 9.694017956963012e+00, 9.975785274470677e+00, 1.025759743679749e+01, ...
      1.053944673424217e+01, 1.082132634085215e+01, 1.110323020698068e+01, 1.138515296630914e+01, ...
      1.166708985517880e+01, 1.194903664242897e+01, 1.223098956822813e+01, 1.251294529062442e+01, ...
      1.279490083873945e+01, 1.307685357169422e+01, 1.335880114249304e+01];
  else
    theta = [ ...
      2.220446049250313e-16, 2.580956802971767e-08, 1.386347866119121e-05, 3.397168839976962e-04, ...
      2.400876357887274e-03, 9.065656407595102e-03, 2.384455532500274e-02, 4.991228871115323e-02, ...
      8.957760203223343e-02, 1.441829761614378e-01, 2.142358068451711e-01, 2.996158913811581e-01, ...
      3.997775336316795e-01, 5.139146936124294e-01, 6.410835233041199e-01, 7.802874256626574e-01, ...
      9.305328460786568e-01, 1.090863719290036e+00, 1.260381060642639e+00, 1.438252596804337e+00, ...
      1.623715950235821e+00, 1.816077816215086e+00, 2.014710780944616e+00, 2.219048869365090e+00, ...
      2.428582524442827e+00, 2.642853457459435e+00, 2.861449633934264e+00, 3.084000544989162e+00, ...
      3.310172839890271e+00, 3.539666348743689e+00, 3.772210495681751e+00, 4.007561086118040e+00, ...
      4.245497442579696e+00, 4.485819859447369e+00, 4.728347345793539e+00, 4.972915626191981e+00, ...
      5.219375371084058e+00, 5.467590630524544e+00, 5.717437447572013e+00, 5.968802630041849e+00, ...
      6.221582661689891e+00, 6.475682736079984e+00, 6.731015898381024e+00, 6.987502282130630e+00, ...
      7.245068429597951e+00, 7.503646685788864e+00, 7.763174657377987e+00, 8.023594728939980e+00, ...
      8.284853629803917e+00, 8.546902045684933e+00, 8.809694269971322e+00, 9.073187890176145e+00, ...
      9.337343505612013e+00, 9.602124472826556e+00, 9.867496675753401e+00];
  end
end
%=============================================================================
