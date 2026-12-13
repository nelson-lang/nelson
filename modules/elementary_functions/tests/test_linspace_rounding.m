%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--REUSE PROCESS-->
% expected values are the exact doubles of the reference implementation
%=============================================================================
% point k is a + k * (b - a) / (n - 1), the ends are a and b
R = linspace(0.3, 1.2, 91);
asserts.isequal(R(71), 1);
asserts.isequal(R([2 9 46 90]), [0.31 0.38 0.7499999999999999 1.19]);
k = 1:89;
asserts.isequal(R, [0.3, 0.3 + k .* (1.2 - 0.3) ./ 90, 1.2]);
%=============================================================================
R = linspace(1, 0, 11);
REF = [1 0.9 0.8 0.7 0.6 0.5 0.4 0.30000000000000004 0.19999999999999996 0.09999999999999998 0];
asserts.isequal(R, REF);
%=============================================================================
R = linspace(-0.7, 0.9, 53);
asserts.isequal(R([1 2 9 46 53]), [-0.7 -0.6692307692307692 -0.4538461538461538 0.6846153846153846 0.9]);
%=============================================================================
% b == -a: (2k - (n - 1)) * (b / (n - 1)), 0 in the middle, symmetric around 0
R = linspace(-pi, pi, 100);
REF = [-3.078126135335454 -2.633860507555079 -0.28559933214452665 1.3010636242139548 ...
       2.5069274710464007];
asserts.isequal(R([2 9 46 71 90]), REF);
asserts.isequal(R, -fliplr(R));
k = 1:98;
asserts.isequal(R(2:99), (2 * k - 99) .* (pi / 99));
R = linspace(0.7, -0.7, 3);
asserts.isequal(R, [0.7 0 -0.7]);
asserts.isequal(1 ./ R(2), Inf);
R = linspace(-0.7, 0.7, 54);
asserts.isequal(R, -fliplr(R));
%=============================================================================
% signed zeros
asserts.isequal(1 ./ linspace(0, 0, 4), [Inf -Inf Inf Inf]);
asserts.isequal(1 ./ linspace(-0, 0, 3), [-Inf Inf Inf]);
asserts.isequal(1 ./ linspace(0, -0, 3), [Inf Inf -Inf]);
asserts.isequal(1 ./ linspace(-0, 0, 2), [-Inf -Inf]);
asserts.isequal(1 ./ linspace(single(0), single(0), 4), single([Inf Inf -Inf -Inf]));
%=============================================================================
% k * (b - a) overflows: a + k * ((b - a) / (n - 1))
asserts.isequal(linspace(0, 1e308, 4), [0 3.333333333333333e+307 6.666666666666666e+307 1e308]);
R = linspace(1e307, 1e308, 50);
REF = [1.183673469387755e+307 1.3673469387755102e+307 1.5510204081632653e+307 1.7346938775510205e+307];
asserts.isequal(R(2:5), REF);
asserts.isequal(R(49), 9.816326530612245e+307);
% b - a overflows: a + (b / (n - 1)) * k - (a / (n - 1)) * k
asserts.isequal(linspace(-1e308, 1.5e308, 5), [-1e308 -3.75e+307 2.5e+307 8.75e+307 1.5e308]);
%=============================================================================
% single: every operation is rounded to single
R = linspace(single(0.3), single(1.2), 91);
asserts.isequal(class(R), 'single');
asserts.isequal(R([2 9 46 71 90]), single([0.3100000023841858 0.3800000250339508 0.75 1 1.190000057220459]));
% single and double: an operation with a double value is done in double and rounded
R = linspace(single(0.3), 1.2, 91);
asserts.isequal(class(R), 'single');
asserts.isequal(R(9), single(0.3799999952316284));
R = linspace(-0.7, single(0.7), 5);
REF = [-0.69999998807907104 -0.34999999403953552 -1.1920929132713809e-08 0.34999996423721313 ...
       0.69999998807907104];
asserts.isequal(R, single(REF));
asserts.isequal(linspace(1e300, single(1), 4), single([Inf Inf Inf 1]));
%=============================================================================
% complex
R = linspace(1 + 2i, 10 + 10i, 4);
asserts.isequal(real(R), [1 4 7 10]);
asserts.isequal(imag(R), [2 4.666666666666666 7.333333333333333 10]);
R = linspace(complex(1, 0), complex(2, 0), 3);
asserts.istrue(isreal(R));
asserts.isequal(R, [1 1.5 2]);
R = linspace(complex(1, 1), complex(2, 0), 1);
asserts.istrue(isreal(R));
asserts.isequal(R, 2);
R = linspace(complex(1, 1), 2, 0);
asserts.istrue(isreal(R));
asserts.isequal(size(R), [1 0]);
R = linspace(complex(1, 2), complex(-1, -2), 5);
asserts.isequal(R, [1+2i 0.5+1i 0 -0.5-1i -1-2i]);
%=============================================================================
