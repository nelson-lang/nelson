%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = ss2zp(varargin)
  % State-space filter parameters to zero-pole-gain form.
  % [z, p, k] = ss2zp(A, B, C, D)
  % [z, p, k] = ss2zp(A, B, C, D, ni)
  narginchk(4, 5);
  nargoutchk(0, 3);
  A = varargin{1};
  B = varargin{2};
  C = varargin{3};
  D = varargin{4};
  if ~isnumeric(A) || ~isnumeric(B) || ~isnumeric(C) || ~isnumeric(D)
    error('Nelson:signal:ss2zp:invalidArguments', 'State-space matrices must be numeric.');
  end
  A = double(A);
  B = double(B);
  C = double(C);
  D = double(D);
  order = size(A, 1);
  if ndims(A) > 2 || size(A, 2) ~= order
    error('Nelson:signal:ss2zp:squareMatrixExpected', 'State matrix must be square.');
  end
  inputCount = size(D, 2);
  outputCount = size(D, 1);
  if isempty(B)
    B = zeros(order, inputCount);
  end
  if isempty(C)
    C = zeros(outputCount, order);
  end
  if size(B, 1) ~= order || size(C, 2) ~= order || size(B, 2) ~= inputCount ...
      || size(C, 1) ~= outputCount
    error('Nelson:signal:ss2zp:sizeMismatch', 'State-space matrices have incompatible sizes.');
  end

  inputIndex = 1;
  if nargin > 4 && ~isempty(varargin{5})
    inputIndex = varargin{5};
    if ~isnumeric(inputIndex) || ~isscalar(inputIndex) || ~isreal(inputIndex) ...
        || inputIndex ~= fix(inputIndex) || inputIndex < 1 || inputIndex > inputCount
      error('Nelson:signal:ss2zp:invalidInputIndex', ...
        'Input index must be an integer between 1 and the number of inputs.');
    end
    inputIndex = double(inputIndex);
  end
  if inputCount == 0 || outputCount == 0
    error('Nelson:signal:ss2zp:sizeMismatch', 'State-space matrices have incompatible sizes.');
  end
  b = B(:, inputIndex);
  d = D(:, inputIndex);

  if order == 0
    p = zeros(0, 1);
  else
    p = eig(A);
    p = p(:);
  end
  k = zeros(outputCount, 1);
  zeroLists = cell(1, outputCount);
  longest = 0;
  scale = max(norm(A, 1), 1);
  for output = 1:outputCount
    [k(output), relativeDegree] = leadingGain(A, b, C(output, :), d(output), scale);
    if k(output) == 0
      zeroLists{output} = zeros(0, 1);
    else
      zeroLists{output} = transmissionZeros(A, b, C(output, :), d(output), order - relativeDegree);
    end
    longest = max(longest, numel(zeroLists{output}));
  end
  z = Inf(longest, outputCount);
  for output = 1:outputCount
    z(1:numel(zeroLists{output}), output) = zeroLists{output};
  end
  if isreal(z) || all(imag(z(:)) == 0)
    z = real(z);
  end

  varargout{1} = z;
  if nargout > 1
    varargout{2} = p;
  end
  if nargout > 2
    varargout{3} = k;
  end
end
%=============================================================================
function [gain, relativeDegree] = leadingGain(A, b, c, d, scale)
  % Gain of the transfer function: its first nonzero Markov parameter,
  % d, c * b, c * A * b, ... The rank of this parameter is the relative degree.
  order = size(A, 1);
  gain = d;
  relativeDegree = 0;
  magnitude = max([norm(b, 1) * norm(c, Inf), abs(d), realmin]);
  if abs(d) > eps * magnitude
    return
  end
  gain = 0;
  v = b;
  factor = 1;
  for degree = 1:order
    candidate = c * v;
    if abs(candidate) > 1e3 * eps * order * magnitude * factor
      gain = candidate;
      relativeDegree = degree;
      return
    end
    v = A * v;
    factor = factor * scale;
  end
  relativeDegree = order;
end
%=============================================================================
function z = transmissionZeros(A, b, c, d, zeroCount)
  % The zeros are the finite generalized eigenvalues of the system pencil
  %   [A b; c d] - s * [I 0; 0 0]
  % which has as many infinite eigenvalues as the relative degree plus one.
  order = size(A, 1);
  if zeroCount <= 0 || order == 0
    z = zeros(0, 1);
    return
  end
  pencil = [A, b; c, d];
  mass = zeros(order + 1, order + 1);
  mass(1:order, 1:order) = eye(order);
  values = eig(pencil, mass);
  values = values(:);
  values = values(isfinite(values));
  if numel(values) > zeroCount
    % rounding turns infinite eigenvalues into very large ones: the expected
    % number of zeros is kept, by increasing magnitude
    [~, rank] = sort(abs(values));
    values = values(rank(1:zeroCount));
  end
  z = values;
end
%=============================================================================
