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
G = tf([2 5 1], [1 2 3]);
C = tf([5, 10], [1, 10]);
sys = feedback(G, C, +1);
asserts.isequal(sys.Numerator, {[2 25 51 10]});
asserts.isequal(sys.Denominator, {[-9 -33 -32 20]});
%=============================================================================
G = tf([2 5 1], [1 2 3]);
C = tf([5, 10], [1, 10]);
sys = feedback(G, C, -1);
asserts.isequal(sys.Numerator, {[2 25 51 10]});
asserts.isequal(sys.Denominator, {[11 57 78 40]});
%=============================================================================
G = tf(1, [1 -0.5], 0.2);
sys = feedback(tf(2), G);
asserts.isequal(sys.Ts, 0.2);
%=============================================================================
A = [-2 3;
  0 -1];
B = [0; -1];
C = [4 5];
D = [0];
G = ss(A, B, C, D);
sys = feedback(1, G);
% The state-space branch must close the loop like the transfer-function path.
sys_tf = feedback(1, tf(G));
asserts.isapprox(sort(pole(sys)), sort(pole(sys_tf)), 1e-6);
asserts.isapprox(sort(pole(sys)), [-3.583; 5.583], 1e-3);
%=============================================================================
