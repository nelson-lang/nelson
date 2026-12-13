%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% frequency response of a transfer function on a dense grid
H = tf([-4 48 -18 250 600], [1 30 282 525 60]);
w = logspace(-2, 3, 20000);
tic();
for k = 1:20
  [mag, phase, wout] = nichols(H, w);
end
toc();
asserts.isequal(size(mag), [1 1 20000]);
asserts.isequal(size(phase), [1 1 20000]);
%=============================================================================
% frequency response of a state-space model with 40 states
n = 40;
A = diag(-(1:n)) + diag(0.5 * ones(n - 1, 1), 1);
B = ones(n, 2);
C = [ones(1, n); (1:n) / n];
sys = ss(A, B, C, zeros(2));
w = logspace(-2, 3, 1000);
tic();
for k = 1:5
  [mag, phase, wout] = nichols(sys, w);
end
toc();
asserts.isequal(size(mag), [2 2 1000]);
asserts.isequal(numel(wout), 1000);
%=============================================================================
