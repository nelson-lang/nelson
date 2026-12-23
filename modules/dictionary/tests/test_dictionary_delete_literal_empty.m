%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% a literal [] removes entries, another empty value does not
msg = _('The number of keys and values must match.');
values_ = {[4 5 6], {4, 5, 6}, ["a", "b", "c"]};
for k = 1:numel(values_)
  A = dictionary([1 2 3], values_{k});
  d = A;
  d(2) = [];
  asserts.isequal(keys(d), [1; 3]);
  d = A;
  d([1 3]) = [];
  asserts.isequal(keys(d), 2);
  d = A;
  d(9) = [];
  asserts.isequal(numEntries(d), 3);
  s = struct();
  s.d = A;
  s.d(2) = [];
  asserts.isequal(keys(s.d), [1; 3]);
  d = A;
  e = [];
  d([]) = e;
  asserts.isequal(numEntries(d), 3);
  %
  asserts.checkerror('e = []; d = A; d(2) = e;', msg);
  asserts.checkerror('e = []; d = A; d(9) = e;', msg);
  asserts.checkerror('d = A; d(2) = zeros(0, 0);', msg);
  asserts.checkerror('d = A; d(2) = zeros(1, 0);', msg);
  asserts.checkerror('e = []; s = struct(); s.d = A; s.d(2) = e;', msg);
end
%=============================================================================
% a direct call of subsasgn removes the entry
d = subsasgn(dictionary([1 2 3], [4 5 6]), substruct('()', {2}), []);
asserts.isequal(keys(d), [1; 3]);
%=============================================================================
% braces store the empty value
d = dictionary([1 2], {4, 5});
e = [];
d{2} = e;
asserts.isequal(d{2}, []);
d{1} = [];
asserts.isequal(numEntries(d), 2);
%=============================================================================
msg = _('Entries cannot be removed from a dictionary without key and value types.');
asserts.checkerror('d = dictionary(); d(2) = [];', msg);
%=============================================================================
% '' is a value for text types only
msg = _('The number of keys and values must match.');
for A = {dictionary([1 2], [10 20]), dictionary(["a" "b"], [10 20]), dictionary([1 2], {1, 2}), configureDictionary('double', 'double')}
  d = A{1};
  asserts.checkerror('d(2) = '''';', msg);
  asserts.checkerror('d(9) = '''';', msg);
  asserts.checkerror('d([1 2]) = '''';', msg);
  asserts.checkerror('e = ''''; d(2) = e;', msg);
end
d = dictionary([1 2], ["x" "y"]);
d(2) = '';
asserts.isequal(values(d), ["x"; ""]);
d = dictionary([1 2], hours([1 2]));
d(1) = '';
d(2) = '03:00:00';
asserts.isequal(hours(values(d)), [NaN; 3]);
% a character is a number for numeric types
d = dictionary([1 2], [10 20]);
d(2) = '5';
asserts.isequal(values(d), [10; 53]);
d([1 2]) = 'ab';
asserts.isequal(values(d), [97; 98]);
d(2) = "5";
asserts.isequal(values(d), [97; 5]);
asserts.checkerror('d(2) = ''abc'';', msg);
msg = sprintf(_('Cannot store a ''%s'' value in a dictionary whose values are ''%s''.'), 'double', 'cell');
asserts.checkerror('d = dictionary([1 2], {1, 2}); d(2) = 5;', msg);
%=============================================================================
