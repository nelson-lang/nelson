%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--CLI MODE-->
%=============================================================================
% isequal and isequaln reach the categorical method whichever value is the
% categorical one: a value of another class is never equal to it.
%=============================================================================
c = categorical({'x'; 'y'; 'x'});
assert_isfalse(isequal([], c));
assert_isfalse(isequal(c, []));
assert_isfalse(isequal(1, c));
assert_isfalse(isequal({}, c, c));
assert_isfalse(isequaln([], c));
assert_istrue(isequal(c, c));
assert_istrue(isequal(c, categorical({'x'; 'y'; 'x'}), c));
assert_istrue(isequaln(c, c));
assert_isfalse(isequal(c, categorical({'x'; 'y'; 'y'})));
%=============================================================================
