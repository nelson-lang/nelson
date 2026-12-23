%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
e = [];
base = [digitsPattern, lettersPattern, digitsPattern];
%=============================================================================
R = base;
R(2) = [];
asserts.isequal(size(R), [1 2]);
asserts.isequal(string(R), string([digitsPattern, digitsPattern]));
R = base;
R(:, 1) = [];
asserts.isequal(string(R(1)), string(lettersPattern));
R = base;
R(2) = e;
asserts.isequal(size(R), [1 2]);
R = base;
R(2) = '';
asserts.isequal(size(R), [1 2]);
R = base;
R(:) = [];
asserts.isequal(size(R), [0 0]);
%=============================================================================
R = base;
asserts.checkerror('R(1, 2) = [];', _('Statement A(...) = [] can only contain one non-colon index.'));
asserts.checkerror('R(5) = [];', _('Index exceeds array bounds.'));
asserts.checkerror('R(2) = 5;', sprintf(_('Value of type ''%s'' is not convertible to ''pattern''.'), 'double'));
asserts.checkerror('R(2) = zeros(1, 0);', sprintf(_('Value of type ''%s'' is not convertible to ''pattern''.'), 'double'));
%=============================================================================
% text is a literal
R(2) = "a.b";
asserts.istrue(contains("xa.by", R(2)));
asserts.isfalse(contains("xacby", R(2)));
R(5) = lettersPattern;
asserts.isequal(size(R), [1 5]);
asserts.isequal(string(R(4)), "");
asserts.istrue(contains("ab", R(5)));
%=============================================================================
