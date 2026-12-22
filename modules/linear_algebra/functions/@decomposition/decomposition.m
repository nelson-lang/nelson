%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef decomposition
  properties (SetAccess = private)
    MatrixSize = [0 0]
    Type = 'triangular'
    ScaleFactor = 1
    IsConjugateTransposed = false
    IsReal = true
    IsSparse = false
    Datatype = 'double'
  end
  properties
    CheckCondition = true
  end
  properties (Access = private)
    Factors = struct()
  end
  %=============================================================================
  methods
    function obj = decomposition(A, varargin)
      narginchk(0, 6);
      if nargin == 0
        A = [];
      end
      if ~isfloat(A) || ~ismatrix(A)
        error('Nelson:decomposition:invalidMatrix', 'Arguments must be matrices of type double or single.');
      end
      [type, part, checkCondition] = parseOptions(varargin);
      A = selectPart(A, part, type);
      if strcmp(type, 'auto')
        type = automaticType(A);
      end
      obj.MatrixSize = size(A);
      obj.Type = type;
      obj.IsReal = isreal(A);
      obj.IsSparse = issparse(A);
      obj.Datatype = class(A);
      obj.CheckCondition = checkCondition;
      obj.Factors = factorize(A, type);
    end
    %=============================================================================
    function x = mldivide(obj, b)
      if ~isa(obj, 'decomposition') || ~isfloat(b)
        error('Nelson:decomposition:invalidMatrix', 'Arguments must be matrices of type double or single.');
      end
      sizes = obj.MatrixSize;
      if obj.IsConjugateTransposed
        sizes = fliplr(sizes);
      end
      if size(b, 1) ~= sizes(1)
        error('Nelson:decomposition:sizeMismatch', 'Matrix dimensions must agree.');
      end
      illConditioned = isIllConditioned(obj);
      if illConditioned
        % the triangular solves would repeat the warning
        [text, id] = lastwarn();
        level = warning('off', 'all');
      end
      if obj.IsConjugateTransposed
        x = solveTransposed(obj.Factors, obj.Type, b);
      else
        x = solveDirect(obj.Factors, obj.Type, b);
      end
      if illConditioned
        warning(level);
        lastwarn(text, id);
        if obj.CheckCondition
          warning('Nelson:operators:matrixNearlySingular', 'Matrix is singular or close to singular: results may be inaccurate.');
        end
      end
      if obj.ScaleFactor ~= 1
        x = x / obj.ScaleFactor;
      end
    end
    %=============================================================================
    function x = mrdivide(b, obj)
      if isa(b, 'decomposition')
        x = scale(b, 1 / scalarFactor(obj));
      else
        x = mldivide(ctranspose(obj), b')';
      end
    end
    %=============================================================================
    function obj = ctranspose(obj)
      obj.IsConjugateTransposed = ~obj.IsConjugateTransposed;
      obj.ScaleFactor = conj(obj.ScaleFactor);
    end
    %=============================================================================
    function r = mtimes(a, b)
      if isa(a, 'decomposition')
        r = scale(a, scalarFactor(b));
      else
        r = scale(b, scalarFactor(a));
      end
    end
    %=============================================================================
    function obj = uminus(obj)
      obj = scale(obj, -1);
    end
    %=============================================================================
    function r = rcond(obj)
      if strcmp(obj.Type, 'qr')
        error('Nelson:decomposition:rcondNotSupported', 'Decompositions of type ''qr'' are not supported.');
      end
      r = obj.Factors.rcond;
    end
    %=============================================================================
    function r = rank(obj)
      if ~strcmp(obj.Type, 'qr')
        error('Nelson:decomposition:rankNotSupported', 'Only supported for decompositions of type ''qr''.');
      end
      r = obj.Factors.rank;
    end
    %=============================================================================
    function tf = isIllConditioned(obj)
      if strcmp(obj.Type, 'qr')
        tf = obj.Factors.rank < min(obj.MatrixSize);
      else
        tf = ~isempty(obj.Factors.rcond) && ~(obj.Factors.rcond >= eps(obj.Datatype));
      end
    end
  end
  %=============================================================================
  methods (Access = private)
    function obj = scale(obj, factor)
      obj.ScaleFactor = obj.ScaleFactor * factor;
    end
  end
end
%=============================================================================
function factor = scalarFactor(value)
  if ~isfloat(value) || ~isscalar(value)
    error('Nelson:decomposition:invalidFactor', 'A decomposition can be multiplied or divided only by a scalar of type double or single.');
  end
  factor = double(value);
end
%=============================================================================
function [type, part, checkCondition] = parseOptions(options)
  type = 'auto';
  part = '';
  checkCondition = true;
  types = {'auto', 'lu', 'qr', 'chol', 'triangular', 'diagonal'};
  k = 1;
  while k <= numel(options)
    if ~(ischar(options{k}) || isStringScalar(options{k}))
      error('Nelson:decomposition:invalidOption', 'Invalid decomposition option.');
    end
    name = lower(char(options{k}));
    if k == 1 && any(strcmp(name, types))
      type = name;
    elseif any(strcmp(name, {'upper', 'lower'})) && isempty(part)
      part = name;
    elseif strcmp(name, 'checkcondition') && k < numel(options)
      k = k + 1;
      checkCondition = options{k};
      if ~(islogical(checkCondition) || isnumeric(checkCondition)) || ~isscalar(checkCondition)
        error('Nelson:decomposition:invalidCheckCondition', 'CheckCondition must be a logical scalar.');
      end
      checkCondition = logical(checkCondition);
    else
      error('Nelson:decomposition:invalidOption', 'Invalid decomposition option.');
    end
    k = k + 1;
  end
  if ~isempty(part) && ~any(strcmp(type, {'chol', 'triangular'}))
    error('Nelson:decomposition:invalidOption', 'Invalid decomposition option.');
  end
end
%=============================================================================
function A = selectPart(A, part, type)
  if isempty(part)
    return
  end
  if strcmp(part, 'upper')
    other = triu(A, 1);
    A = triu(A);
  else
    other = tril(A, -1);
    A = tril(A);
  end
  if strcmp(type, 'chol')
    A = A + other';
  end
end
%=============================================================================
function type = automaticType(A)
  if size(A, 1) ~= size(A, 2)
    type = 'qr';
  elseif istriu(A) || istril(A)
    type = 'triangular';
  elseif ishermitian(A) && all(real(diag(A)) > 0)
    [~, failure] = chol(A);
    if failure == 0
      type = 'chol';
    else
      type = 'lu';
    end
  else
    type = 'lu';
  end
end
%=============================================================================
function factors = factorize(A, type)
  factors = struct();
  if ~strcmp(type, 'qr') && size(A, 1) ~= size(A, 2)
    error('Nelson:decomposition:squareExpected', 'Square matrix expected.');
  end
  switch type
    case 'lu'
      [factors.L, factors.U, factors.P] = lu(A);
    case 'chol'
      failure = 1;
      if ishermitian(A)
        [factors.R, failure] = chol(A);
      end
      if failure ~= 0
        error('Nelson:decomposition:positiveDefiniteExpected', 'Hermitian positive definite matrix expected.');
      end
    case 'triangular'
      if ~istriu(A) && ~istril(A)
        error('Nelson:decomposition:triangularExpected', 'Triangular matrix expected.');
      end
      factors.T = A;
    case 'diagonal'
      if ~isdiag(A)
        error('Nelson:decomposition:diagonalExpected', 'Diagonal matrix expected.');
      end
      factors.D = full(diag(A));
      values = abs(factors.D);
      factors.rcond = min(values) / max(values);
    otherwise
      factors = pivotedQR(full(A));
  end
  if ~isfield(factors, 'rcond')
    if isempty(A)
      factors.rcond = [];
    elseif issparse(A)
      factors.rcond = 1 / condest(A);
    else
      factors.rcond = rcond(A);
    end
  end
end
%=============================================================================
function factors = pivotedQR(A)
  % A(:, p) = Q * R, with a rank set from the diagonal of R
  factors = struct();
  [Q, R, E] = qr(A, 0);
  if ~isvector(E) || size(E, 1) == size(E, 2) && numel(E) > 1
    [~, E] = max(E, [], 1);
  end
  values = abs(diag(R));
  if size(R, 1) == 1 || size(R, 2) == 1
    values = abs(R(1:min(1, numel(R))));
  end
  tolerance = 0;
  if ~isempty(values)
    tolerance = max(size(A)) * eps(class(A)) * values(1);
  end
  r = sum(values > tolerance);
  factors.Q = Q(:, 1:r);
  factors.R = R(1:r, 1:r);
  factors.permutation = E;
  factors.size = size(A);
  factors.rank = r;
  factors.rcond = [];
  factors.A = A;
end
%=============================================================================
function x = solveDirect(factors, type, b)
  switch type
    case 'lu'
      x = factors.U \ (factors.L \ (factors.P * b));
    case 'chol'
      x = factors.R \ (factors.R' \ b);
    case 'triangular'
      x = factors.T \ b;
    case 'diagonal'
      x = b ./ factors.D;
    otherwise
      x = zeros(factors.size(2), size(b, 2), 'like', factors.Q(1:0) + b(1:0));
      x(factors.permutation(1:factors.rank), :) = factors.R \ (factors.Q' * b);
  end
end
%=============================================================================
function x = solveTransposed(factors, type, b)
  switch type
    case 'lu'
      x = factors.P' * (factors.L' \ (factors.U' \ b));
    case 'chol'
      x = solveDirect(factors, type, b);
    case 'triangular'
      x = factors.T' \ b;
    case 'diagonal'
      x = b ./ conj(factors.D);
    otherwise
      other = pivotedQR(factors.A');
      x = solveDirect(other, type, b);
  end
end
%=============================================================================
