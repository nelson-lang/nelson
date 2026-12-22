%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Blocks compiled to more than 65535 instructions.
%=============================================================================
nl = newline;
nLines = 1600;
big = repmat(['x = [', repmat('1 2 ', 1, 25), '];', nl], 1, nLines);
%=============================================================================
% if / elseif / else
code = ['r = 0; x = 0;', nl, 'if c == 1', nl, big, 'r = 1;', nl, 'elseif c == 2', nl, 'r = 2;', nl, ...
  'else', nl, big, 'r = 3;', nl, 'end', nl, 's = r;'];
for c = 1:3
  eval(code);
  asserts.isequal(r, c);
  asserts.isequal(s, c);
  asserts.isequal(isequal(x, 0), c == 2);
end
%=============================================================================
% for and while, with break and continue, before and after the limit
code = ['r = 0;', nl, 'for k = 1:5', nl, 'if k == 2, continue, end', nl, 'if k == 4, break, end', nl, ...
  big, 'r = r + k;', nl, 'end', nl, ...
  'n = 0; m = 0;', nl, 'while n < 4', nl, 'n = n + 1;', nl, 'if n == 2, continue, end', nl, ...
  'm = m + n;', nl, 'end', nl, 'q = 0;', nl, 'for k = [], q = 1; end', nl, ...
  'for v = {1, 2, 3}, q = q + v{1}; end', nl, 'for k = 1:100, q = q + k * 2; end'];
eval(code);
asserts.isequal(r, 4);
asserts.isequal(k, 100);
asserts.isequal(n, 4);
asserts.isequal(m, 8);
asserts.isequal(q, 10106);
%=============================================================================
code = ['n = 0;', nl, 'while true', nl, 'n = n + 1;', nl, big, 'if n > 2 && n < 10, break, end', nl, 'end'];
eval(code);
asserts.isequal(n, 3);
%=============================================================================
% switch
code = ['switch c', nl, 'case 1', nl, big, 'r = 1;', nl, 'case {2, 3}', nl, 'r = 23;', nl, ...
  'otherwise', nl, 'r = -1;', nl, 'end'];
expected = [1, 23, 23, -1];
for c = 1:4
  eval(code);
  asserts.isequal(r, expected(c));
end
%=============================================================================
% try
code = ['r = '''';', nl, 'try', nl, big, 'error(''a:b'', ''first'');', nl, 'catch e', nl, 'r = e.identifier;', nl, ...
  'end', nl, 'try', nl, 'z = 1;', nl, 'catch', nl, 'z = 2;', nl, 'end'];
eval(code);
asserts.isequal(r, 'a:b');
asserts.isequal(z, 1);
%=============================================================================
% function file: line of an error after the limit, then the compiled artifact
directory = tempname();
mkdir(directory);
source = [directory, '/large_block_probe.m'];
filewrite(source, ['function r = large_block_probe(c)', nl, 'r = 0;', nl, 'if c > 0', nl, big, 'r = 1;', nl, ...
  'end', nl, 'if c > 1', nl, 'error(''large:probe'', ''late'');', nl, 'end', nl, 'end', nl]);
addpath(directory);
asserts.isequal(large_block_probe(0), 0);
asserts.isequal(large_block_probe(1), 1);
line = 0;
try
  large_block_probe(2);
catch e
  line = e.stack(1).line;
end
asserts.isequal(line, nLines + 7);
rmpath(directory);
if ~iswasm()
  compiled = [directory, '/compiled'];
  mkdir(compiled);
  destination = [compiled, '/large_block_probe.nbc'];
  __bytecode_artifact__('compile', source, destination);
  asserts.istrue(contains(__bytecode_artifact__('inspect', destination), 'JUMP_FAR'));
  addpath(compiled);
  asserts.istrue(endsWith(which('large_block_probe'), '.nbc'));
  asserts.isequal(large_block_probe(0), 0);
  asserts.isequal(large_block_probe(1), 1);
  rmpath(compiled);
end
rmdir(directory, 's');
%=============================================================================
% other limits raise an error
constants = reshape(sprintf('%06d.5 ', 1:70000), [], 100);
constants(end, :) = ';';
asserts.throws(['x = [', constants(:)', '];'], 'too');
%=============================================================================
