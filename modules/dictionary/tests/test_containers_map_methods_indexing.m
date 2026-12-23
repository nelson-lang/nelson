%=============================================================================

% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================

% This file is part of Nelson.
%=============================================================================

% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================

% the result of keys and values cannot be indexed directly
m = containers.Map({'a', 'b'}, {1, [1 2 3]});
id = 'Nelson:containersMap:chainedReference';
msg = _('The value of a key cannot be indexed directly: store it in a variable first.');
asserts.checkerror('m.values{1}', msg);
asserts.checkerror('m.keys{1}', msg);
asserts.checkerror('m.keys(){1}', msg);
asserts.checkerror('m.values({''b''}){1}', msg);
q.m = m;
asserts.checkerror('q.m.values{1}', msg);
isRefused = false;
try
  x = m.values{1};
catch ME
  isRefused = strcmp(ME.identifier, id);
end
asserts.istrue(isRefused);
%=============================================================================
v = m.values;
asserts.isequal(v{2}, [1 2 3]);
asserts.isequal(m.values({'b'}), {[1 2 3]});
asserts.isequal(numel(m.keys), 2);
asserts.isequal(q.m.keys, {'a', 'b'});
asserts.isequal(class(m.Count), 'uint64');
%=============================================================================
% fields with the same names in a structure
s.keys = {1, 2};
s.values.x = 3;
asserts.isequal(s.keys{2}, 2);
asserts.isequal(s.values.x, 3);
%=============================================================================

