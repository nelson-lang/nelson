%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [Afun, AHfun, n] = iterativeOperator(A, b, transposeFlag, rectangular)
  % A * x and A' * x on the device for the iterative solvers: a matrix (host or device, dense or
  % sparse) goes to the device once; a function handle is called as it is, with 'notransp' or
  % 'transp' when the solver needs the adjoint product (transposeFlag); n is the number of
  % unknowns
  if nargin < 3
    transposeFlag = false;
  end
  if nargin < 4
    rectangular = false;
  end
  if ~iscolumn(b)
    error('Nelson:linear_algebra:dimensionMismatch', _('Matrix and vector dimensions must agree.'));
  end
  m = size(b, 1);
  n = m;
  if isa(A, 'function_handle')
    if transposeFlag
      Afun = @(x) A(x, 'notransp');
      AHfun = @(x) A(x, 'transp');
      if rectangular
        n = numel(AHfun(zeros(m, 1, 'single', 'gpuArray')));
      end
    else
      Afun = A;
      AHfun = [];
    end
    return
  end
  if ~rectangular && size(A, 1) ~= size(A, 2)
    error('Nelson:linear_algebra:expectedSquareMatrix', _('Square matrix expected.'));
  end
  if size(A, 1) ~= m
    error('Nelson:linear_algebra:dimensionMismatch', _('Matrix and vector dimensions must agree.'));
  end
  n = size(A, 2);
  if ~isgpuarray(A)
    A = gpuArray(A);
  end
  Afun = @(x) A * x;
  AH = [];
  if transposeFlag
    AH = A';
  end
  AHfun = @(x) AH * x;
end
%=============================================================================
