%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = residuez(varargin)
  % Partial fraction expansion of a transfer function in powers of z^(-1).
  % [r, p, k] = residuez(b, a)
  % [b, a] = residuez(r, p, k)
  %
  %   B(z)       r(1)                  r(n)
  %   ---- = ----------------- + ... + ----------------- + k(1) + k(2) * z^(-1) + ...
  %   A(z)   1 - p(1) * z^(-1)         1 - p(n) * z^(-1)
  %
  % A pole of multiplicity m is repeated m times in p and its residues are
  % those of the terms 1 / (1 - p * z^(-1)) ^ j, for j = 1 ... m.
  narginchk(2, 3);
  if nargin == 2
    nargoutchk(0, 3);
    [r, p, k] = expand(varargin{1}, varargin{2});
    varargout{1} = r;
    if nargout > 1
      varargout{2} = p;
    end
    if nargout > 2
      varargout{3} = k;
    end
  else
    nargoutchk(0, 2);
    [b, a] = recombine(varargin{1}, varargin{2}, varargin{3});
    varargout{1} = b;
    if nargout > 1
      varargout{2} = a;
    end
  end
end
%=============================================================================
function [r, p, k] = expand(b, a)
  b = coefficientRow(b, 'Numerator');
  a = coefficientRow(a, 'Denominator');
  if isempty(a) || a(1) == 0
    error('Nelson:signal:residuez:zeroLeadingDenominator', ...
      'First denominator coefficient must be nonzero.');
  end
  if isempty(b)
    b = 0;
  end
  b = b / a(1);
  a = a / a(1);
  % trailing zeros of the denominator are not poles
  a = a(1:find(a ~= 0, 1, 'last'));
  poleCount = numel(a) - 1;

  % direct terms: quotient of the division in powers of z^(-1)
  if numel(b) >= numel(a)
    [quotient, remainder] = deconv(fliplr(b), fliplr(a));
    k = fliplr(quotient);
    remainder = fliplr(remainder);
    remainder = remainder(1:poleCount);
  else
    k = [];
    remainder = [b, zeros(1, poleCount - numel(b))];
  end
  if poleCount == 0
    r = zeros(0, 1);
    p = zeros(0, 1);
    return
  end

  [p, multiplicity] = groupedPoles(roots(a));
  % remainder(x) = sum(r(j) * A(x) / (1 - p(j) * x) ^ multiplicity(j)), x = z^(-1)
  system = zeros(poleCount, poleCount);
  for j = 1:poleCount
    system(:, j) = cofactorPolynomial(p, multiplicity, j, poleCount);
  end
  r = system \ remainder(:);
  if isreal(b) && isreal(a)
    [r, p] = conjugateSymmetric(r, p);
  end
end
%=============================================================================
function [b, a] = recombine(r, p, k)
  if ~isnumeric(r) || ~isnumeric(p) || ~isnumeric(k)
    error('Nelson:signal:residuez:invalidArguments', 'Residues, poles and direct terms must be numeric.');
  end
  r = double(r(:));
  p = double(p(:));
  k = reshape(double(k), 1, []);
  if numel(r) ~= numel(p)
    error('Nelson:signal:residuez:sizeMismatch', 'Residues and poles must have the same length.');
  end
  poleCount = numel(p);
  a = poly(p);
  a = reshape(a, 1, []);

  % multiplicity index of each pole within a run of equal consecutive poles
  multiplicity = ones(poleCount, 1);
  tolerance = 1e-3;
  for j = 2:poleCount
    if abs(p(j) - p(j - 1)) <= tolerance * max(abs(p(j)), 1)
      multiplicity(j) = multiplicity(j - 1) + 1;
    end
  end

  b = zeros(1, poleCount);
  for j = 1:poleCount
    b = b + r(j) * cofactorPolynomial(p, multiplicity, j, poleCount).';
  end
  if ~isempty(k)
    direct = conv(k, a);
    b = [b, zeros(1, numel(direct) - numel(b))] + direct;
  end
  if isempty(b)
    b = 0;
  end
  b = withoutNegligibleImaginaryPart(b);
  a = withoutNegligibleImaginaryPart(a);
end
%=============================================================================
function v = coefficientRow(v, name)
  if ~isnumeric(v) || (~isempty(v) && ~isvector(v))
    error('Nelson:signal:residuez:invalidCoefficients', '%s coefficients must be a numeric vector.', name);
  end
  v = reshape(double(v), 1, []);
end
%=============================================================================
function [poles, multiplicity] = groupedPoles(poles)
  % Poles by decreasing magnitude. Poles closer than the tolerance are merged
  % into one pole (their mean) and multiplicity counts 1, 2, ... inside it.
  tolerance = 1e-3;
  count = numel(poles);
  [~, order] = sort(abs(poles), 'descend');
  poles = poles(order);
  multiplicity = ones(count, 1);
  remaining = true(count, 1);
  sorted = zeros(count, 1);
  position = 0;
  for j = 1:count
    if ~remaining(j)
      continue
    end
    members = find(remaining & abs(poles - poles(j)) <= tolerance * max(abs(poles(j)), 1));
    remaining(members) = false;
    range = position + (1:numel(members));
    sorted(range) = mean(poles(members));
    multiplicity(range) = (1:numel(members)).';
    position = position + numel(members);
  end
  poles = sorted;
end
%=============================================================================
function c = cofactorPolynomial(p, multiplicity, j, count)
  % Coefficients, in increasing powers of x, of A(x) / (1 - p(j) * x) ^ multiplicity(j),
  % where A(x) = prod(1 - p * x): the factor of pole j is used multiplicity(j)
  % times less than in A, the other factors are unchanged.
  first = j - multiplicity(j) + 1;
  kept = true(count, 1);
  kept(first:j) = false;
  c = reshape(poly(p(kept)), [], 1);
  c = [c; zeros(count - numel(c), 1)];
end
%=============================================================================
function [r, p] = conjugateSymmetric(r, p)
  % Real coefficients: real poles have real residues.
  realPoles = abs(imag(p)) <= 100 * eps * max(abs(p), 1);
  p(realPoles) = real(p(realPoles));
  r(realPoles) = real(r(realPoles));
  if all(realPoles)
    p = real(p);
    r = real(r);
  end
end
%=============================================================================
function v = withoutNegligibleImaginaryPart(v)
  if ~isreal(v) && all(abs(imag(v)) <= 1e-10 * max(max(abs(v)), 1))
    v = real(v);
  end
end
%=============================================================================
