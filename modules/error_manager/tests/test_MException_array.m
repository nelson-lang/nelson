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
base = [MException('a:b', 'x'), MException('c:d', 'y'), MException('e:f', 'z')];
%=============================================================================
R = base;
R(2) = [];
asserts.isequal(class(R), 'MException');
asserts.isequal(size(R), [1 2]);
asserts.isequal(R(2).identifier, 'e:f');
R = base;
R(:, [1 3]) = [];
asserts.isequal(R.identifier, 'c:d');
R = base;
R(:) = [];
asserts.isequal(size(R), [0 0]);
asserts.isequal(class(R), 'MException');
%=============================================================================
R = base;
R(2) = R(1);
asserts.isequal(R(2).message, 'x');
R(4) = base(2);
asserts.isequal(size(R), [1 4]);
asserts.isequal(R(4).message, 'y');
%=============================================================================
R = base;
msg = sprintf(_('Value of type ''%s'' is not convertible to ''MException''.'), 'double');
asserts.checkerror('R(2) = e;', msg);
asserts.checkerror('R(2) = 5;', msg);
asserts.checkerror('R(1, 2) = [];', _('Statement A(...) = [] can only contain one non-colon index.'));
asserts.checkerror('R(5) = [];', _('Index exceeds array bounds.'));
asserts.checkerror('R(6) = R(1);', _('An MException array cannot have elements without a value.'));
asserts.checkerror('R(1).message = ''new'';', _('Cannot set read-only property of MException.'));
asserts.isequal(size(R), [1 3]);
%=============================================================================
% a written '' deletes, a variable that contains '' does not
R = base;
R(2) = '';
asserts.isequal({R.identifier}, {base([1, 3]).identifier});
R = base;
t = '';
msg = sprintf(_('Value of type ''%s'' is not convertible to ''MException''.'), 'char');
asserts.checkerror('R(2) = t;', msg);
asserts.isequal(size(R), [1 3]);
%=============================================================================
