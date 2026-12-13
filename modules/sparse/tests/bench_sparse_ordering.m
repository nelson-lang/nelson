%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% 5-point Laplacian on a 300 x 300 grid
k = 300;
n = k * k;
idx = reshape(1:n, k, k);
i = [idx(:); reshape(idx(1:end-1, :), [], 1); reshape(idx(2:end, :), [], 1); ...
     reshape(idx(:, 1:end-1), [], 1); reshape(idx(:, 2:end), [], 1)];
j = [idx(:); reshape(idx(2:end, :), [], 1); reshape(idx(1:end-1, :), [], 1); ...
     reshape(idx(:, 2:end), [], 1); reshape(idx(:, 1:end-1), [], 1)];
v = [4 * ones(n, 1); -ones(4 * k * (k - 1), 1)];
A = sparse(i, j, v, n, n);
tic(); p = amd(A); toc()
tic(); p = amd(A, struct('dense', 1)); toc()
tic(); p = colamd(A); toc()
tic(); [p, stats] = colamd(A, [0.5 0.5]); toc()
% random pattern
S = sprand(20000, 20000, 5e-4);
tic(); p = amd(S); toc()
tic(); p = colamd(S); toc()
%=============================================================================
