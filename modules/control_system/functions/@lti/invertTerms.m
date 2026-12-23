%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function terms = invertTerms(terms)
  % inverse of a square matrix of {numerator, denominator} terms
  n = size(terms, 1);
  [coefficients, columnDenominators] = commonDenominators(terms);
  % M is the adjugate up to a sign, and c the determinant with the same sign
  M = identityMatrix(n);
  for k = 1:n
    adjugate = M;
    product = multiplyMatrices(coefficients, M);
    c = 0;
    for i = 1:n
      c = addPolynomials(c, product{i, i});
    end
    c = removeSmallCoefficients(-c / k);
    M = product;
    for i = 1:n
      M{i, i} = addPolynomials(M{i, i}, c);
    end
  end
  if all(c == 0)
    terms(:) = {{NaN, 1}};
    return
  end
  for i = 1:n
    for j = 1:n
      numerator = removeSmallCoefficients(-conv(columnDenominators{i}, adjugate{i, j}));
      if all(numerator == 0)
        terms{i, j} = {0, 1};
      else
        terms{i, j} = {numerator / c(1), c / c(1)};
      end
    end
  end
end
%=============================================================================
function [coefficients, columnDenominators] = commonDenominators(terms)
  n = size(terms, 1);
  coefficients = cell(n, n);
  columnDenominators = cell(1, n);
  for j = 1:n
    factors = {};
    position = zeros(1, n);
    for i = 1:n
      denominator = removeSmallCoefficients(terms{i, j}{2});
      found = find(cellfun(@(x) isequal(x, denominator), factors), 1);
      if isempty(found)
        factors{end + 1} = denominator;
        found = numel(factors);
      end
      position(i) = found;
    end
    columnDenominators{j} = multiplyAll(factors);
    for i = 1:n
      others = factors([1:position(i) - 1, position(i) + 1:end]);
      coefficients{i, j} = conv(terms{i, j}{1}, multiplyAll(others));
    end
  end
end
%=============================================================================
function p = multiplyAll(factors)
  p = 1;
  for k = 1:numel(factors)
    p = conv(p, factors{k});
  end
end
%=============================================================================
function M = identityMatrix(n)
  M = num2cell(eye(n));
end
%=============================================================================
function M = multiplyMatrices(X, Y)
  n = size(X, 1);
  M = cell(n, n);
  for i = 1:n
    for j = 1:n
      p = 0;
      for k = 1:n
        p = addPolynomials(p, conv(X{i, k}, Y{k, j}));
      end
      M{i, j} = p;
    end
  end
end
%=============================================================================
function p = addPolynomials(p, q)
  len = max(numel(p), numel(q));
  p = [zeros(1, len - numel(p)), p] + [zeros(1, len - numel(q)), q];
end
%=============================================================================
function p = removeSmallCoefficients(p)
  % leading coefficients left by rounding errors would add false roots
  p = reshape(p, 1, []);
  first = find(abs(p) > 1e-13 * max(abs(p)), 1);
  if isempty(first)
    p = 0;
  else
    p = p(first:end);
  end
end
%=============================================================================
