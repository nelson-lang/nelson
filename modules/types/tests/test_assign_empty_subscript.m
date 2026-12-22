%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% an empty subscript selects nothing, also with several subscripts
A = magic(3);
B = A;
B([1 2], []) = A([1 2], []);
asserts.isequal(B, A);
e = [];
B([1 2], []) = e;
asserts.isequal(B, A);
B([], []) = e;
asserts.isequal(B, A);
B(:, 2) = [];
asserts.isequal(B, A(:, [1 3]));
asserts.checkerror('B = magic(3); B([1 2], [1 2]) = [];', _('Statement A(...) = [] can only contain one non-colon index.'));
%=============================================================================
