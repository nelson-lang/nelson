%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 2-->
H = tf([1 -1], [1 1 1], -1);
z = 1 + j;
frsp = evalfr(H, z);
REF = 0.2308 + 0.1538i;
asserts.isapprox(frsp, REF, 1e-3);
%=============================================================================
numerator = {[2, 0], [1, 3]};
denominator = {[4, 0, 3, -1], [1, 3, 5]};
sys = tf(numerator, denominator);
z = 1 + j;
frsp = evalfr(sys, z);
REF = [0.0637 - 0.2166i, 0.4157 - 0.1348i];
asserts.isapprox(frsp, REF, 1e-3);
%=============================================================================
% Descriptor model (E ~= I): the response uses C * ((z*E - A) \ B) + D.
A = [-2 3; 0 -1];
B = [0; -1];
C = [4 5];
D = 0;
sys = ss(A, B, C, D);
sys.E = [2 0; 0 1];
z = 1 + 1i;
asserts.isapprox(evalfr(sys, z), C * ((z * sys.E - A) \ B) + D, 1e-10);
%=============================================================================
