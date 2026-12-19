%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
assert_isequal(bitand(12, 10), 8);
assert_isequal(bitor(12, 10), 14);
assert_isequal(bitxor(12, 10), 6);
assert_isequal(bitand(12, 10, 'uint8'), 8);
assert_isequal(bitor(12, 10, 'uint8'), 14);
assert_isequal(bitxor(12, 10, 'uint8'), 6);
%=============================================================================
tooFew = _('Not enough input arguments.');
tooMany = _('Too many input arguments.');
assert_checkerror('bitand()', tooFew);
assert_checkerror('bitor()', tooFew);
assert_checkerror('bitxor()', tooFew);
assert_checkerror('bitand(1)', tooFew);
assert_checkerror('bitor(1)', tooFew);
assert_checkerror('bitxor(1)', tooFew);
assert_checkerror('bitand(1, 2, ''uint8'', 4)', tooMany);
assert_checkerror('bitor(1, 2, ''uint8'', 4)', tooMany);
assert_checkerror('bitxor(1, 2, ''uint8'', 4)', tooMany);
%=============================================================================
