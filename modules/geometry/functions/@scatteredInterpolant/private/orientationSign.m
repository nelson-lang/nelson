%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function s = orientationSign(points, facets, q)
  % sign of det([V_1 - q; ...; V_nd - q]) for the facet vertices V_j and the point q of each row;
  % a floating-point value far enough from 0 gives the sign, the others are computed exactly
  [m, nd] = size(q);
  s = zeros(m, 1);
  if m == 0
    return
  end
  delta = cell(1, nd);
  for j = 1:nd
    delta{j} = points(facets(:, j), :) - q;
  end
  if nd == 2
    t1 = delta{1}(:, 1) .* delta{2}(:, 2);
    t2 = delta{1}(:, 2) .* delta{2}(:, 1);
    d = t1 - t2;
    bound = 8 * eps * (abs(t1) + abs(t2));
  elseif nd == 3
    a = delta{1};
    b = delta{2};
    c = delta{3};
    m1 = b(:, 2) .* c(:, 3);
    m2 = b(:, 3) .* c(:, 2);
    m3 = b(:, 3) .* c(:, 1);
    m4 = b(:, 1) .* c(:, 3);
    m5 = b(:, 1) .* c(:, 2);
    m6 = b(:, 2) .* c(:, 1);
    d = a(:, 1) .* (m1 - m2) + a(:, 2) .* (m3 - m4) + a(:, 3) .* (m5 - m6);
    bound = 16 * eps * (abs(a(:, 1)) .* (abs(m1) + abs(m2)) + abs(a(:, 2)) .* (abs(m3) + abs(m4)) + ...
      abs(a(:, 3)) .* (abs(m5) + abs(m6)));
  else
    d = zeros(m, 1);
    bound = Inf(m, 1);
  end
  certain = abs(d) > bound;
  s(certain) = sign(d(certain));
  rest = find(~certain);
  if ~isempty(rest)
    s(rest) = exactOrientationSign(points, facets(rest, :), q(rest, :));
  end
end
%=============================================================================
function s = exactOrientationSign(points, facets, q)
  % det([V_1, 1; ...; V_nd, 1; q, 1]) expanded over the permutations: each term is a product
  % of nd coordinates, split into 2^(nd - 1) doubles without rounding, and the sign of
  % the exact sum of all of them is found
  [m, nd] = size(q);
  n = nd + 1;
  rows = cell(1, n);
  for j = 1:nd
    rows{j} = points(facets(:, j), :);
  end
  rows{n} = q;
  order = perms(1:n);
  width = 2 ^ (nd - 1);
  terms = zeros(m, size(order, 1) * width);
  for k = 1:size(order, 1)
    sigma = order(k, :);
    product = [];
    for i = 1:n
      if sigma(i) <= nd
        factor = rows{i}(:, sigma(i));
        if isempty(product)
          product = factor;
        else
          [high, low] = twoProduct(product, factor);
          product = [high, low];
        end
      end
    end
    terms(:, (k - 1) * width + (1:width)) = permutationSign(sigma) * product;
  end
  s = exactSumSign(terms);
end
%=============================================================================
function p = permutationSign(sigma)
  inversions = 0;
  for i = 1:numel(sigma) - 1
    inversions = inversions + nnz(sigma(i + 1:end) < sigma(i));
  end
  p = 1 - 2 * mod(inversions, 2);
end
%=============================================================================
function [p, e] = twoProduct(a, b)
  % a .* b == p + e exactly, by Dekker's splitting of each factor into two 26-bit halves
  p = a .* b;
  [aHigh, aLow] = splitDouble(a);
  [bHigh, bLow] = splitDouble(b);
  e = aLow .* bLow - (((p - aHigh .* bHigh) - aLow .* bHigh) - aHigh .* bLow);
end
%=============================================================================
function [high, low] = splitDouble(a)
  c = 134217729 * a;
  high = c - (c - a);
  low = a - high;
end
%=============================================================================
function s = exactSumSign(x)
  % sign of the exact sum of each row: passes of error-free additions move the rounded
  % sum to the last column and the exact errors to the others, until the sum outweighs them
  [m, k] = size(x);
  s = zeros(m, 1);
  todo = (1:m)';
  for pass = 1:3 * k
    for j = 2:k
      a = x(:, j - 1);
      b = x(:, j);
      total = a + b;
      part = total - a;
      x(:, j - 1) = (a - (total - part)) + (b - part);
      x(:, j) = total;
    end
    rest = sum(abs(x(:, 1:k - 1)), 2);
    done = abs(x(:, k)) > 2 * rest | (x(:, k) == 0 & rest == 0);
    s(todo(done)) = sign(x(done, k));
    x = x(~done, :);
    todo = todo(~done);
    if isempty(todo)
      return
    end
  end
  s(todo) = sign(x(:, k));
end
%=============================================================================
