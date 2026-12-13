%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
M = reshape(linspace(0, 0.999, 1000000), 1000, 1000);
tic(); K = ellipke(M); toc();
tic(); [K, E] = ellipke(M); toc();
tic(); [K, E] = ellipke(single(M)); toc();
U = reshape(linspace(-10, 10, 1000000), 1000, 1000);
tic(); SN = ellipj(U, 0.5); toc();
tic(); [SN, CN, DN] = ellipj(U, M); toc();
tic(); [SN, CN, DN] = ellipj(single(U), single(M)); toc();
%=============================================================================
