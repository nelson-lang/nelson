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
x = randn(100003, 1);
X = randn(4099, 16);
s = randn(1, 65536);
s(1) = s(1) + 300;
tic();
for k = 1:5
  y1 = czt(x, 50021, exp(-2i * pi * 1e-6), exp(2i * pi * 0.1));
  y2 = czt(X);
  [c1, nd] = cceps(s);
  [c2, ym] = rceps(s);
end
toc();
asserts.isequal(size(y1), [50021 1]);
asserts.isequal(size(y2), size(X));
asserts.isequal(size(c1), size(s));
asserts.isequal(size(c2), size(s));
asserts.isequal(size(ym), size(s));
%=============================================================================
