%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function B = cplxpair(varargin)
  % Sort complex numbers into complex conjugate pairs.
  % B = cplxpair(A)
  % B = cplxpair(A, tol)
  % B = cplxpair(A, [], dim)
  % B = cplxpair(A, tol, dim)
  narginchk(1, 3);
  nargoutchk(0, 1);
  A = varargin{1};
  if ~isnumeric(A) && ~islogical(A)
    error('Nelson:cplxpair:invalidInput', 'Input must be numeric.');
  end
  if ~isfloat(A)
    A = double(A);
  end

  tol = 100 * eps(class(A));
  if nargin > 1 && ~isempty(varargin{2})
    tol = varargin{2};
    if ~isnumeric(tol) || ~isscalar(tol) || ~isreal(tol) || ~(tol >= 0) || ~(tol < 1)
      error('Nelson:cplxpair:invalidTolerance', ...
        'Tolerance must be a real scalar greater than or equal to 0 and less than 1.');
    end
    tol = double(tol);
  end

  sizeOfA = size(A);
  if nargin > 2 && ~isempty(varargin{3})
    dim = varargin{3};
    if ~isnumeric(dim) || ~isscalar(dim) || ~isreal(dim) || dim ~= fix(dim) || dim < 1
      error('Nelson:cplxpair:invalidDimension', 'Dimension must be a positive integer scalar.');
    end
    dim = double(dim);
  else
    dim = find(sizeOfA ~= 1, 1, 'first');
    if isempty(dim)
      dim = 1;
    end
  end
  if isempty(A) || dim > numel(sizeOfA)
    B = A;
    if ~isempty(A)
      checkAllReal(A, tol);
      B = real(A);
    end
    return
  end

  % the working dimension becomes the first one, each column is one sequence
  order = [dim, 1:dim - 1, dim + 1:numel(sizeOfA)];
  B = permute(A, order);
  sizeOfB = size(B);
  B = reshape(B, sizeOfB(1), []);
  for column = 1:size(B, 2)
    B(:, column) = pairedColumn(B(:, column), tol);
  end
  if ~isreal(B) && all(imag(B(:)) == 0)
    B = real(B);
  end
  B = ipermute(reshape(B, sizeOfB), order);
end
%=============================================================================
function checkAllReal(A, tol)
  if any(abs(imag(A(:))) > tol * abs(A(:)))
    error('Nelson:cplxpair:complexValuesNotPaired', 'Complex numbers can''t be paired.');
  end
end
%=============================================================================
function v = pairedColumn(v, tol)
  % Conjugate pairs by increasing real part, the element with the negative
  % imaginary part first in each pair, then the real elements, increasing.
  isRealElement = abs(imag(v)) <= tol * abs(v);
  realElements = sort(real(v(isRealElement)));
  complexElements = v(~isRealElement);
  if isempty(complexElements)
    v = realElements;
    return
  end
  lower = orderedHalf(complexElements(imag(complexElements) < 0), tol);
  upper = orderedHalf(complexElements(imag(complexElements) > 0), tol);
  if numel(lower) ~= numel(upper) || any(abs(lower - conj(upper)) > tol * abs(lower))
    error('Nelson:cplxpair:complexValuesNotPaired', 'Complex numbers can''t be paired.');
  end
  pairs = [lower.'; conj(lower).'];
  v = [pairs(:); realElements];
end
%=============================================================================
function half = orderedHalf(half, tol)
  % Elements of one half plane by increasing real part; elements whose real
  % parts are equal within the tolerance are ordered by decreasing magnitude of
  % their imaginary part, so that both half planes get the same order.
  count = numel(half);
  if count < 2
    return
  end
  [~, index] = sort(real(half));
  half = half(index);
  realPart = real(half);
  isNewGroup = [true; diff(realPart) > tol * abs(half(2:end))];
  group = cumsum(isNewGroup);
  if group(end) == count
    return
  end
  [~, index] = sortrows([group, -abs(imag(half))]);
  half = half(index);
end
%=============================================================================
