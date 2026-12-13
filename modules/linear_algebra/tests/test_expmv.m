%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--REUSE PROCESS-->
A = [1 1i 0; 0 0 2i; 0 0 -1];
b = [2; 1; 3];
F = expmv(A, b, 0.25);
asserts.isapprox(F, expm(0.25 * A) * b, 1e-14);
asserts.isapprox(F, [2.3796 + 0.2840i; 1.0000 + 1.3272i; 2.3364], 1e-4);
asserts.isapprox(expmv(A, b), expm(A) * b, 1e-14);
%=============================================================================
% function handle: A(flag, X) with the flags "real", "notransp" and "transp"
M = magic(4);
handle = @(flag, X) applyMagic(flag, X);
F = expmv(handle, [1; 2; 4; 5], 0.03);
asserts.isapprox(F, expm(0.03 * M) * [1; 2; 4; 5], 1e-14);
asserts.isapprox(F, [6.1135; 7.4895; 9.4533; 10.2221], 1e-4);
%=============================================================================
% equally spaced values of t
X0 = [5; -1; 1];
A = [0 5 0; 0 -5 2; 0 2 -1];
tvals = linspace(0, 10, 100);
F = expmv(A, X0, tvals);
asserts.isequal(size(F), [3 100]);
for k = [1 2 50 100]
  asserts.isapprox(F(:, k), expm(tvals(k) * A) * X0, 1e-12);
end
%=============================================================================
tvals = [0.1 0.5 0.55 2 -1];
F = expmv(A, X0, tvals);
for k = 1:numel(tvals)
  asserts.isapprox(F(:, k), expm(tvals(k) * A) * X0, 1e-13);
end
%=============================================================================
n = 500;
e = ones(n, 1);
S = spdiags([e, -2 * e, e], -1:1, n, n);
b = (1:n)';
asserts.isapprox(expmv(S, b), expm(full(S)) * b, 1e-13);
%=============================================================================
Fs = expmv(single([1 2; 3 4]), single([1; 1]));
asserts.isequal(class(Fs), 'single');
asserts.isapprox(double(Fs), expm([1 2; 3 4]) * [1; 1], 1e-5);
asserts.isequal(expmv(zeros(3), [1; 2; 3], 5), [1; 2; 3]);
asserts.isequal(size(expmv([], zeros(0, 1))), [0 1]);
%=============================================================================
asserts.checkerror('expmv(eye(2), [1 2])', _('Second input argument must be a full column vector of floating-point values.'));
asserts.checkerror('expmv(eye(2), [1; 2; 3])', _('Second input argument must have as many rows as the first one.'));
asserts.checkerror('expmv(eye(2), [1; 2], 1i)', _('Third input argument must be a real scalar or a real vector.'));
%=============================================================================
function out = applyMagic(flag, X)
  Am = magic(size(X, 1));
  switch flag
    case "real"
      out = isreal(Am);
    case "notransp"
      out = Am * X;
    case "transp"
      out = Am' * X;
  end
end
%=============================================================================
