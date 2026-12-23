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
% Bug 5: fscanf '%f' must be read as a double (was single -> precision loss).
f = [tempname(), '.txt'];
filewrite(f, '3.14');
fid = fopen(f, 'r');
R = fscanf(fid, '%f');
fclose(fid);
rmfile(f);
asserts.isequal(R, 3.14);
%=============================================================================
f = [tempname(), '.txt'];
filewrite(f, '0.30000000000000004');
fid = fopen(f, 'r');
R = fscanf(fid, '%f');
fclose(fid);
rmfile(f);
asserts.isequal(R, 0.30000000000000004);
%=============================================================================
% Bug 2: fscanf '%s' token longer than the old fixed 8192-byte stack buffer
% used to overflow the stack. It must now read without crashing.
BIG = repmat('a', 1, 100000);
f = [tempname(), '.txt'];
filewrite(f, BIG);
fid = fopen(f, 'r');
R = fscanf(fid, '%s');
fclose(fid);
rmfile(f);
asserts.isequal(numel(R), 100000);
%=============================================================================
% Bug 1: fscanf '%c' reads all characters (whitespace included).
f = [tempname(), '.txt'];
filewrite(f, 'hello world');
fid = fopen(f, 'r');
R = fscanf(fid, '%c');
fclose(fid);
rmfile(f);
asserts.isequal(R, 'hello world');
%=============================================================================
% the scan stops at the first item that does not match the format
contents = {'1.2.3', '1 2 3', '50 7', '50%7', 'x1'};
formats = {'%d.%d', '%d,%d', '%d%%%d', '%d%%%d', '%*d%c'};
expected = {[1; 2], 1, 50, [50; 7], []};
positions = [3, 1, 2, 4, 0];
for k = 1:numel(contents)
  filename = [tempname(), '.txt'];
  filewrite(filename, contents{k});
  fid = fopen(filename, 'r');
  R = fscanf(fid, formats{k});
  position = ftell(fid);
  fclose(fid);
  delete(filename);
  asserts.isequal(R, expected{k});
  asserts.isequal(position, positions(k));
end
%=============================================================================
% escape sequences written in the format
newLine = char(10);
tab = char(9);
contents = {['1,2.5', newLine, '3,4.5', newLine], ['1', tab, '2', tab], '1 2 3', ['a1', newLine, 'a2'], '1\n2\n', ['1', newLine, newLine, '2']};
formats = {'%d,%f\n', '%d\t', '%d\t', 'a%d\n', '%d\\n', '%d\r\n'};
expected = {[1; 2.5; 3; 4.5], [1; 2], [1; 2; 3], [1; 2], [1; 2], [1; 2]};
for k = 1:numel(contents)
  filename = [tempname(), '.txt'];
  filewrite(filename, contents{k});
  fid = fopen(filename, 'r');
  R = fscanf(fid, formats{k});
  fclose(fid);
  delete(filename);
  asserts.isequal(R, expected{k});
end
%=============================================================================
