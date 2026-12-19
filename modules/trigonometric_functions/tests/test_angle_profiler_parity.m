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
operations = {'deg2rad', 'rad2deg'};
for j = 1:numel(operations)
  for k = 1:numel(values)
    profile('off');
    regular = feval(operations{j}, values{k});
    profile('on');
    measured = feval(operations{j}, values{k});
    profile('off');

    asserts.isequal(class(measured), class(regular));
    asserts.isequal(isreal(measured), isreal(regular));
    asserts.isequal(num2hex(real(measured)), num2hex(real(regular)));
    asserts.isequal(num2hex(imag(measured)), num2hex(imag(regular)));
  end
end
profile('clear');
%=============================================================================
