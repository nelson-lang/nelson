%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% stable models with the requested sizes
rng(1);
for k = 1:20
  sys = rss(4, 2, 3);
  asserts.isequal(size(sys), [2 3]);
  asserts.isequal(order(sys), 4);
  asserts.istrue(isstable(sys));
  sys = drss(5);
  asserts.isequal(sys.Ts, -1);
  asserts.istrue(isstable(sys));
end
asserts.isequal(size(rss(2, 3, 1, 2)), [3 1 2 1]);
asserts.isequal(order(rss(0)), 0);
asserts.isequal(size(rss(2, 0, 1)), [0 1]);
asserts.checkerror("rss(-1)", sprintf(_('%s expected.'), 'Nonnegative integers'));
asserts.checkerror("drss(1.5)", sprintf(_('%s expected.'), 'Nonnegative integers'));
%=============================================================================
