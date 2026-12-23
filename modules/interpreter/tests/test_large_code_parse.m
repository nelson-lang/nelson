%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Long statement lists, matrix rows, columns and argument lists are read in order.
%=============================================================================
nl = newline;
n = 20000;
%=============================================================================
% statements
r = 0;
eval(repmat(['r = r + 1;', nl], 1, n));
asserts.isequal(r, n);
eval(['if true', nl, repmat(['r = [r(1) + 1 2;3 4];', nl], 1, n), 'end']);
asserts.isequal(r, [2 * n, 2; 3, 4]);
%=============================================================================
% one row, one column, rows of several elements
values = 1:n;
eval(['r = [', sprintf('%d ', values), '];']);
asserts.isequal(r, values);
eval(['r = [', sprintf('%d\n', values), '];']);
asserts.isequal(r, values');
eval(['r = [', sprintf('%d, %d;', [values; -values]), '];']);
asserts.isequal(r, [values', -values']);
eval(['r = {', sprintf('''a%d'', "b";\n', values), '};']);
asserts.isequal(size(r), [n, 2]);
asserts.isequal(r([1, end], :), {'a1', "b"; ['a', num2str(n)], "b"});
%=============================================================================
% nested lists
eval(['r = {[', sprintf('%d ', values), '], {', sprintf('%d;', values), '}, [1 2;3 4]};']);
asserts.isequal(r{1}, values);
asserts.isequal(r{2}, num2cell(values'));
asserts.isequal(r{3}, [1, 2; 3, 4]);
%=============================================================================
% many names
m = 5000;
eval([sprintf('v%d = %d;\n', [1:m; 1:m]), 'r = [', sprintf('v%d ', 1:m), '];']);
asserts.isequal(r, 1:m);
code = [sprintf('w%d = %d\n', [1:m; 1:m]), 'r = w1 + w', num2str(m), ';'];
txt = evalc(code);
asserts.istrue(contains(txt, ['w', num2str(m)]));
asserts.isequal(r, m + 1);
%=============================================================================
% arguments, case and elseif
eval(['r = horzcat(', sprintf('%d, ', 1:m), '0);']);
asserts.isequal(r, [1:m, 0]);
code = ['switch s', nl, sprintf('case %d\n r = %d;\n', [1:m; 2:m + 1]), 'otherwise', nl, 'r = 0;', nl, 'end'];
for s = [1, 2, m, m + 1]
  eval(code);
  asserts.isequal(r, (s + 1) * (s <= m));
end
code = ['if s == 0', nl, 'r = 0;', nl, sprintf('elseif s == %d\n r = %d;\n', [1:m; 2:m + 1]), ...
  'else', nl, 'r = -1;', nl, 'end'];
for s = [0, 1, m, m + 1]
  eval(code);
  if s == 0
    expected = 0;
  elseif s <= m
    expected = s + 1;
  else
    expected = -1;
  end
  asserts.isequal(r, expected);
end
%=============================================================================
% long texts
long = repmat('it''''s ""', 1, n);
eval(['r = ''', long, ''';']);
asserts.isequal(r, repmat('it''s ""', 1, n));
eval(['r = "', long, '";']);
asserts.isequal(r, string(repmat('it''''s "', 1, n)));
%=============================================================================
% function file with a long comment, local and nested functions
directory = tempname();
mkdir(directory);
cleaner = onCleanup(@() rmdir(directory, 's'));
code = ['function r = long_code_file(x)', nl, '%{', nl, repmat(['function comment', nl], 1, n), ...
  '%}', nl, ...
  repmat(['x = x + 1;', nl], 1, n), 'r = add(x);', nl, 'end', nl, ...
  'function r = add(x)', nl, 'r = x + 1;', nl, 'end', nl];
filewrite([directory, '/long_code_file.m'], code);
r = evalInFolder(directory, 'long_code_file(1)');
asserts.isequal(r, n + 2);
%=============================================================================
% command words followed by more code
here = pwd();
txt = evalc(['cd', nl, 'x = 1;']);
asserts.isfalse(isempty(txt));
asserts.isequal(x, 1);
eval(['dir = 3;', nl, 'dir = dir + 1;', nl, 'ls = dir (1) + 1;', nl, 'x = 2;']);
asserts.isequal([dir, ls, x], [4, 5, 2]);
eval(['cd ''', directory, '''', nl, 'x = pwd();', nl, 'cd ''', here, ''' % back', nl, 'y = 1;']);
asserts.isequal(pwd(), here);
asserts.isequal(strrep(x, '\', '/'), strrep(directory, '\', '/'));
clear cleaner;
%=============================================================================
function r = evalInFolder(directory, command)
  previous = cd(directory);
  restore = onCleanup(@() cd(previous));
  r = eval(command);
end
%=============================================================================
