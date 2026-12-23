%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% Bug 1: '%c' without width used to crash (stack buffer[-1] = 0 on EOF).
% Expected behavior reads ALL remaining characters (whitespace included) as a char row.
R = sscanf('42', '%c');
asserts.isequal(R, '42');
asserts.isequal(class(R), 'char');
%=============================================================================
R = sscanf('  42', '%c');
asserts.isequal(R, '  42');
%=============================================================================
% Multiple '%c' conversions (used to crash on the trailing EOF read).
R = sscanf('ab', '%c%c%c%c');
asserts.isequal(R, 'ab');
asserts.isequal(class(R), 'char');
%=============================================================================
% Bug 2: '%s' token longer than the old fixed 8192-byte stack buffer used to
% overflow the stack. It must now read without crashing.
BIG = repmat('a', 1, 100000);
R = sscanf(BIG, '%s');
asserts.isequal(numel(R), 100000);
asserts.isequal(R, BIG);
%=============================================================================
% Bug 5: '%f' must be read as a double (was read as single -> precision loss).
R = sscanf('3.14', '%f');
asserts.isequal(R, 3.14);
%=============================================================================
R = sscanf('0.30000000000000004', '%f');
asserts.isequal(R, 0.30000000000000004);
%=============================================================================
% A value not exactly representable in single precision must survive.
R = sscanf('0.1', '%f');
asserts.isequal(R, 0.1);
%=============================================================================
% the scan stops at the first item that does not match the format
[R, count, msg, next] = sscanf('1.2.3', '%d.%d');
asserts.isequal(R, [1; 2]);
asserts.isequal(count, 2);
asserts.isequal(msg, _('Matching failure in format.'));
asserts.isequal(next, 4);
asserts.isequal(sscanf('2.0.0.0 (Forge)', '%d.%d'), [2; 0]);
%=============================================================================
[R, count, msg, next] = sscanf('1 2 3', '%d,%d');
asserts.isequal(R, 1);
asserts.isequal(next, 2);
asserts.isequal(sscanf('50 7', '%d%%%d'), 50);
asserts.isequal(sscanf('50%7', '%d%%%d'), [50; 7]);
asserts.isequal(sscanf('1.5:2:3', '%f:%f'), [1.5; 2]);
asserts.isequal(sscanf('x1', '%*d%c'), []);
asserts.isequal(sscanf('3,4', '%d , %d'), [3; 4]);
%=============================================================================
% escape sequences written in the format
newLine = char(10);
tab = char(9);
contents = {['1,2.5', newLine, '3,4.5', newLine], ['1', tab, '2', tab], '1 2 3', ['a1', newLine, 'a2'], '1\n2\n', ['1', newLine, newLine, '2']};
formats = {'%d,%f\n', '%d\t', '%d\t', 'a%d\n', '%d\\n', '%d\r\n'};
expected = {[1; 2.5; 3; 4.5], [1; 2], [1; 2; 3], [1; 2], [1; 2], [1; 2]};
for k = 1:numel(contents)
  asserts.isequal(sscanf(contents{k}, formats{k}), expected{k});
end
%=============================================================================
