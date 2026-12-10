%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% xcorr returns single for single data (it was returning double).
%=============================================================================
x = single([1 2 3]);
c = xcorr(x);
asserts.isequal(class(c), 'single');
asserts.isequal(c, single([3 8 14 8 3]));
%=============================================================================
c = xcorr(x, double([1 2 3]));
asserts.isequal(class(c), 'single');
%=============================================================================
c = xcorr(x', 'biased');
asserts.isequal(class(c), 'single');
asserts.isequal(c, single([3 8 14 8 3]' / 3));
%=============================================================================
[c, lags] = xcorr(x, 1);
asserts.isequal(class(c), 'single');
asserts.isequal(c, single([8 14 8]));
asserts.isequal(lags, [-1 0 1]);
%=============================================================================
M = single([1 2; 3 4; 5 6]);
c = xcorr(M, 1);
asserts.isequal(class(c), 'single');
asserts.isequal(size(c), [3 4]);
asserts.isequal(c, single(xcorr(double(M), 1)));
%=============================================================================
asserts.isequal(class(xcorr([1 2 3])), 'double');
%=============================================================================
rng(5);
z = single(1000 + rand(1e4, 1));
c = xcorr(z, 3);
cd = xcorr(double(z), 3);
asserts.isequal(class(c), 'single');
asserts.istrue(max(abs(double(c) - cd) ./ abs(cd)) < 1e-6);
%=============================================================================
