%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% one function: a local function call costs more than the product of two 3-element vectors
%#ok<NLS0014,NLS0015,NLS0026>
function c = cross(varargin)
  % same errors as narginchk(2, 3) and nargoutchk(0, 1), which cost more than a small product
  if nargin < 2
    error('Nelson:narginchk:notEnoughInputs', 'Not enough input arguments.');
  end
  if nargin > 3
    error('Nelson:narginchk:tooManyInputs', 'Too many input arguments.');
  end
  if nargout > 1
    error('Nelson:nargoutchk:tooManyOutputs', 'Too many output arguments.');
  end

  a = varargin{1};
  b = varargin{2};

  if nargin == 3
    dim = varargin{3};
    if ~isscalar(dim) || ischar(dim)
      error('Nelson:special_functions:invalidDimension', 'Dimension argument must be a positive integer scalar.');
    end
  end

  if isvector(a) && isvector(b)
    if nargin == 3
      isWrongLength = size(a, dim) ~= 3 || size(b, dim) ~= 3;
    else
      isWrongLength = numel(a) ~= 3 || numel(b) ~= 3;
    end
    if isWrongLength
      error('Nelson:cross:invalidLength', 'Length must 3 in the dimension in which the cross product expected.');
    end
    a1 = a(1); a2 = a(2); a3 = a(3);
    b1 = b(1); b2 = b(2); b3 = b(3);
    c = [a2 .* b3 - a3 .* b2, a3 .* b1 - a1 .* b3, a1 .* b2 - a2 .* b1];
    if size(a, 2) == 1 && size(b, 2) == 1
      c = c.';
    end
    return
  end

  sz = size(a);
  if ~isequal(sz, size(b))
    error('Nelson:dimagree:sizeExpected', 'Same size expected.');
  end
  if nargin == 3
    if size(a, dim) ~= 3
      error('Nelson:cross:invalidLength', 'Length must 3 in the dimension in which the cross product expected.');
    end
    dim = double(dim);
  else
    dim = find(sz == 3, 1);
    if isempty(dim)
      error('Nelson:cross:noLength3Dimension', 'At least one dimension of length 3 expected.');
    end
  end

  % the array is seen as p x 3 x q, the components being its middle index;
  % they are indexed inside each product: keeping them as variables is slower on large arrays
  p = prod(sz(1:dim - 1));
  q = prod(sz(dim + 1:end));
  if q == 1
    if numel(sz) > 2
      a = reshape(a, p, 3);
      b = reshape(b, p, 3);
    end
    c = [a(:, 2) .* b(:, 3) - a(:, 3) .* b(:, 2), a(:, 3) .* b(:, 1) - a(:, 1) .* b(:, 3), ...
         a(:, 1) .* b(:, 2) - a(:, 2) .* b(:, 1)];
  elseif p == 1
    if numel(sz) > 2
      a = reshape(a, 3, q);
      b = reshape(b, 3, q);
    end
    % joining columns then transposing is faster than stacking rows
    c = [(a(2, :) .* b(3, :) - a(3, :) .* b(2, :)).', (a(3, :) .* b(1, :) - a(1, :) .* b(3, :)).', ...
         (a(1, :) .* b(2, :) - a(2, :) .* b(1, :)).'].';
  else
    a = reshape(a, p, 3, q);
    b = reshape(b, p, 3, q);
    c = cat(2, a(:, 2, :) .* b(:, 3, :) - a(:, 3, :) .* b(:, 2, :), ...
            a(:, 3, :) .* b(:, 1, :) - a(:, 1, :) .* b(:, 3, :), ...
            a(:, 1, :) .* b(:, 2, :) - a(:, 2, :) .* b(:, 1, :));
  end
  if numel(sz) > 2
    c = reshape(c, sz);
  end
end
%=============================================================================
