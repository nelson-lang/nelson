%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
A = zeros(2, 0, 3);

asserts.isequal(any(A, 2), false(2, 1, 3));
asserts.isequal(all(A, 2), true(2, 1, 3));
asserts.isequal(size(any(A, 1)), [1, 0, 3]);
asserts.isequal(size(all(A, 1)), [1, 0, 3]);
asserts.isequal(size(any(A, 3)), [2, 0]);
asserts.isequal(size(all(A, 3)), [2, 0]);
asserts.isequal(size(any(A, 4)), [2, 0, 3]);
asserts.isequal(size(all(A, 4)), [2, 0, 3]);
asserts.isequal(size(any(A)), [1, 0, 3]);
asserts.isequal(size(all(A)), [1, 0, 3]);

asserts.isequal(all(A, 'all'), true);
asserts.isequal(all(zeros(0, 3), "all"), true);
asserts.isequal(any(A, 'all'), false);

asserts.isequal(all([], 1), true(1, 0));
