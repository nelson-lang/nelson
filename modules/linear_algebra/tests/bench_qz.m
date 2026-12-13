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
rng(1);
N = 500;
A = randn(N);
B = randn(N);
tic(); [AA, BB, Q, Z] = qz(A, B); toc()
tic(); [AA, BB, Q, Z, V, W] = qz(A, B, 'real'); toc()
tic(); [AAS, BBS, QS, ZS] = ordqz(AA, BB, Q, Z, 'udi'); toc()
[U, T] = schur(A);
tic(); [US, TS] = ordschur(U, T, 'lhp'); toc()
%=============================================================================
