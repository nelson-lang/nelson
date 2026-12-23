%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
asserts.isequal(nargin('zpkdata'), -1);
asserts.isequal(nargout('zpkdata'), -1);
%=============================================================================
s = zpk(-1, [-2 -3], 5, 0.1);
[z, p, k, Ts] = zpkdata(s);
asserts.isequal(z, {-1});
asserts.isequal(p, {[-2; -3]});
asserts.isequal(k, 5);
asserts.isequal(Ts, 0.1);
[z, p, k] = zpkdata(s, 'v');
asserts.isequal(z, -1);
asserts.isequal(p, [-2; -3]);
%=============================================================================
[z, p, k] = zpkdata(tf({1, [2 4]}, {[1 1], [1 3]}));
asserts.isequal(size(z), [1 2]);
asserts.isapprox(z{2}, -2, 1e-12);
asserts.isapprox(p{2}, -3, 1e-12);
asserts.isapprox(k, [1 2], 1e-12);
%=============================================================================
asserts.checkerror('zpkdata(42)', sprintf(_('%s expected.'), 'LTI model'));
%=============================================================================
