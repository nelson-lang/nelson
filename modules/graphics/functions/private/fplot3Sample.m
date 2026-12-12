%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [x, y, z] = fplot3Sample(functions, range, meshDensity)
  % a curve in space sampled on one grid of t, also when its range changes
  numberOfPoints = parameterizedLinePointCount(range, meshDensity);
  t = linspace(range(1), range(2), numberOfPoints);
  x = evaluateFunction(functions{1}, t);
  y = evaluateFunction(functions{2}, t);
  z = evaluateFunction(functions{3}, t);
  x = x(:)';
  y = y(:)';
  z = z(:)';
  if numel(x) ~= numel(y) || numel(x) ~= numel(z)
    error('Nelson:fplot:invalidFunctionValues', 'Function values must have the same number of elements.');
  end
end
%=============================================================================
function numberOfPoints = parameterizedLinePointCount(range, meshDensity)
  if abs(diff(range)) <= 1
    numberOfPoints = max(2, 2 * meshDensity - 1);
  else
    numberOfPoints = max(2, 14 * meshDensity + 7);
  end
end
%=============================================================================
function values = evaluateFunction(fun, x)
  try
    values = fun(x);
  catch
    values = scalarEvaluate(fun, x);
  end
  if isscalar(values)
    values = values + zeros(size(x));
  end
  if ~isnumeric(values) || ~isreal(values)
    error('Nelson:graphics:invalidFunctionOutput', 'Function must return real numeric values.');
  end
  if numel(values) ~= numel(x)
    values = scalarEvaluate(fun, x);
  end
end
%=============================================================================
function values = scalarEvaluate(fun, x)
  values = zeros(size(x));
  for k = 1:numel(x)
    values(k) = fun(x(k));
  end
end
%=============================================================================
