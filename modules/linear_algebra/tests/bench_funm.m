%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 4-->
% <--REUSE PROCESS-->
rng(3);
N = 300;
A = randn(N) / sqrt(N);
tic(); F = funm(A, @exp); toc()
tic(); F = funm(A, @cos); toc()
tic(); F = funm(A + 4 * eye(N), @log); toc()
M = diag(ones(N - 1, 1), 1) + 2 * eye(N);
tic(); F = funm(M, @sin); toc()
%=============================================================================
