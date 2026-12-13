%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function value = optimScalarValue(fun, x, extra, funValCheck)
  % value of a scalar solver function; NaN and complex values are errors when funValCheck is true
  value = optimCall(fun, x, extra{:});
  if ~(isa(value, 'double') || isa(value, 'single')) || ~isscalar(value)
    error('Nelson:optimization:valueNotFloatScalar', 'Function must return a scalar of type double or single.');
  end
  if funValCheck
    if ~isreal(value)
      error('Nelson:optimization:valueComplex', 'Function returned a complex value at x = %g.', real(x));
    end
    if isnan(value)
      error('Nelson:optimization:valueNaN', 'Function returned NaN at x = %g.', real(x));
    end
  end
end
%=============================================================================
