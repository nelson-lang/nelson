%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% a map with a value type refuses empty values
msg = _('Specified value type does not match the type expected for this container.');
asserts.checkerror('M = containers.Map([1 2 3], [4 5 6]); M(2) = [];', msg);
asserts.checkerror('e = []; M = containers.Map([1 2 3], [4 5 6]); M(2) = e;', msg);
asserts.checkerror('M = containers.Map([1 2 3], [4 5 6]); M(9) = zeros(1, 0);', msg);
asserts.checkerror('M = containers.Map({''a'', ''b''}, {4, 5}); M(''b'') = [];', msg);
asserts.checkerror('M = containers.Map({''a'', ''b''}, {true, false}); M(''b'') = [];', msg);
asserts.checkerror('M = containers.Map({''a'', ''b''}, {''x'', ''y''}); M(''b'') = [];', msg);
asserts.checkerror('M = containers.Map(''KeyType'', ''char'', ''ValueType'', ''int32''); M(''b'') = [];', msg);
M = containers.Map([1 2 3], [4 5 6]);
try
  M(2) = [];
catch
end
asserts.isequal(M(2), 5);
%=============================================================================
% empty text in a map of text
M = containers.Map({'a', 'b'}, {'x', 'y'});
M('b') = '';
asserts.isequal(M('b'), '');
%=============================================================================
% any value is accepted by the value type 'any'
M = containers.Map({'a', 'b'}, {4, 'x'});
M('a') = [];
asserts.isequal(M('a'), []);
M = containers.Map('a', [1 2]);
asserts.isequal(M.ValueType, 'any');
M('a') = [];
asserts.isequal(M('a'), []);
%=============================================================================
