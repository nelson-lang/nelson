%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
rng(1);
x = filter(1, [1 -1.2 0.8 -0.3], randn(65536, 1));
X = filter(1, [1 -0.5 0.25], randn(4096, 64));
lags = (0:512)';
R = (0.9 .^ lags) * (1:2000) + 0.5 * cos(0.3 * lags) * ones(1, 2000);
R(1, :) = 2 * R(1, :);
tic();
for k = 1:5
  [a1, g1] = lpc(x, 64);
  [a2, g2] = lpc(X, 32);
  [a3, e3, k3] = levinson(R, 512);
end
toc();
asserts.isequal(size(a1), [1 65]);
asserts.isequal(size(a2), [64 33]);
asserts.isequal(size(g2), [64 1]);
asserts.isequal(size(a3), [2000 513]);
asserts.isequal(size(e3), [2000 1]);
asserts.isequal(size(k3), [512 2000]);
%=============================================================================
