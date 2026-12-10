%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% normalize returns single for single data (it was returning double); the computation stays in
% double and is rounded once.
%=============================================================================
x = single([1 2 3]);
[B, C, S] = normalize(x);
asserts.isequal(class(B), 'single');
asserts.isequal(class(C), 'single');
asserts.isequal(class(S), 'single');
asserts.isequal(B, single([-1 0 1]));
asserts.isequal(C, single(2));
asserts.isequal(S, single(1));
%=============================================================================
[B, C, S] = normalize(x, 'range');
asserts.isequal(class(B), 'single');
asserts.isequal(class(C), 'single');
asserts.isequal(class(S), 'single');
asserts.isequal(B, single([0 0.5 1]));
%=============================================================================
B = normalize(x, 'center');
asserts.isequal(class(B), 'single');
asserts.isequal(B, single([-1 0 1]));
%=============================================================================
[B, C, S] = normalize([1 2 3]);
asserts.isequal(class(B), 'double');
asserts.isequal(class(C), 'double');
asserts.isequal(class(S), 'double');
%=============================================================================
rng(5);
y = single(1000 + rand(1e6, 1));
B = normalize(y);
asserts.isequal(class(B), 'single');
asserts.istrue(max(abs(double(B) - normalize(double(y)))) < 1e-3);
%=============================================================================
