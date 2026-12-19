%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
negativeZero = -1 / Inf;
values = {complex(Inf, 2), complex(30, Inf), complex(Inf, 0), ...
  complex(NaN, 0), complex(negativeZero, negativeZero)};
factors = [pi / 180, 180 / pi];
for j = 1:numel(factors)
  for k = 1:numel(values)
    profile('off');
    regularLeft = factors(j) * values{k};
    regularRight = values{k} * factors(j);
    regularDot = factors(j) .* values{k};
    profile('on');
    measuredLeft = factors(j) * values{k};
    measuredRight = values{k} * factors(j);
    measuredDot = factors(j) .* values{k};
    profile('off');

    asserts.isequal(isreal(measuredLeft), isreal(regularLeft));
    asserts.isequal(num2hex(real(measuredLeft)), num2hex(real(regularLeft)));
    asserts.isequal(num2hex(imag(measuredLeft)), num2hex(imag(regularLeft)));
    asserts.isequal(isreal(measuredRight), isreal(regularRight));
    asserts.isequal(num2hex(real(measuredRight)), num2hex(real(regularRight)));
    asserts.isequal(num2hex(imag(measuredRight)), num2hex(imag(regularRight)));
    asserts.isequal(isreal(measuredDot), isreal(regularDot));
    asserts.isequal(num2hex(real(measuredDot)), num2hex(real(regularDot)));
    asserts.isequal(num2hex(imag(measuredDot)), num2hex(imag(regularDot)));
  end
end
% A 1-by-1 CSC value must keep the sparse multiplication path.
sparseComplex = sparse(complex(Inf, 2));
profile('off');
regularSparse = (pi / 180) * sparseComplex;
profile('on');
measuredSparse = (pi / 180) * sparseComplex;
profile('off');

asserts.istrue(issparse(measuredSparse));
asserts.isequal(class(measuredSparse), class(regularSparse));
asserts.isequal(isreal(measuredSparse), isreal(regularSparse));
asserts.isequal(num2hex(real(full(measuredSparse))), num2hex(real(full(regularSparse))));
asserts.isequal(num2hex(imag(full(measuredSparse))), num2hex(imag(full(regularSparse))));
profile('clear');
%=============================================================================
