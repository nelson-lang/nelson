%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% A conversion asked with more digits does not change the next ones.
d = dec2hex([0 0 0], 2);
assert_isequal(d, ['00'; '00'; '00']);
assert_isequal(dec2hex([15 0 0], 1), ['F'; '0'; '0']);
assert_isequal(dec2hex(5, 4), '0005');
assert_isequal(dec2hex(5), '5');
assert_isequal(dec2bin(5, 8), '00000101');
assert_isequal(dec2bin(5), '101');
assert_isequal(dec2base(10, 3, 5), '00101');
assert_isequal(dec2base(10, 3), '101');
%=============================================================================
