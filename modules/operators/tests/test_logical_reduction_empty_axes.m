%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
a = zeros(2, 0, 3, 'single');
asserts.isequal(all(a, 2), true(2, 1, 3));
asserts.isequal(any(a, 2), false(2, 1, 3));
asserts.isequal(all(a, 1), false(1, 0, 3));
asserts.isequal(any(a, 1), false(1, 0, 3));
asserts.isequal(all(a, 4), false(2, 0, 3));
asserts.isequal(any(a, 4), false(2, 0, 3));
asserts.isequal(all(a), false(1, 0, 3));
asserts.isequal(any(a), false(1, 0, 3));
asserts.isequal(all(a, [2 3]), true(2, 1));
asserts.isequal(any(a, [2 3]), false(2, 1));
asserts.isequal(all(a, [3 2]), true(2, 1));
asserts.isequal(any(a, [3 2]), false(2, 1));
asserts.isequal(all(a, 'all'), true);
asserts.isequal(any(a, "all"), false);
%=============================================================================
b = zeros(0, 2, 0, 3);
asserts.isequal(all(b, 3), false(0, 2, 1, 3));
asserts.isequal(any(b, 3), false(0, 2, 1, 3));
asserts.isequal(all(b, [1 3]), true(1, 2, 1, 3));
asserts.isequal(any(b, [1 3]), false(1, 2, 1, 3));
c = zeros(2, 3, 0);
asserts.isequal(all(c, 3), true(2, 3));
asserts.isequal(any(c, 3), false(2, 3));
d = zeros(1, 0, 3);
asserts.isequal(all(d), true(1, 1, 3));
asserts.isequal(any(d), false(1, 1, 3));
asserts.isequal(all(d, 1), false(1, 0, 3));
asserts.isequal(any(d, 1), false(1, 0, 3));
%=============================================================================
asserts.isequal(all([]), true);
asserts.isequal(any([]), false);
asserts.isequal(all([], 1), false(1, 0));
asserts.isequal(any([], 1), false(1, 0));
asserts.isequal(all([], 2), false(0, 1));
asserts.isequal(any([], 2), false(0, 1));
asserts.isequal(all(zeros(0, 3, 'single'), 1), true(1, 3));
asserts.isequal(any(zeros(0, 3, 'single'), 1), false(1, 3));
%=============================================================================
