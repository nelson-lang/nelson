%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ENGLISH IMPOSED-->
% Every line of a large file is formatted, wherever its tokens are.
workdir = tempname();
mkdir(workdir);
workdirCleanup = onCleanup(@() rmdir(workdir, 's')); %#ok<NLS0004>
nl = char(10);
count = 20000;
fixtureFile = [workdir, '/large_file.m'];
%=============================================================================
% Many lines: block comments, metaclass queries and texts keep their place.
source = repmat(['%{', nl, 'kept  as is', nl, '%}', nl, 'if a', nl, 'x=[1,2]; % c', nl, ...
  'm=?A; s=''b,c'';', nl, 'end', nl], 1, count / 8);
expected = repmat(['%{', nl, 'kept  as is', nl, '%}', nl, 'if a', nl, '  x = [1, 2]; % c', nl, ...
  '  m = ?A; s = ''b,c'';', nl, 'end', nl], 1, count / 8);
filewrite(fixtureFile, source);
smartindent(fixtureFile, 2, false, true);
formatted = strrep(fileread(fixtureFile, 'char', 'native'), char([13, 10]), nl);
asserts.istrue(isequal(formatted, expected));
%=============================================================================
% One long line, then a last line.
source = ['x=[', repmat('a+1,', 1, count), '1];', nl, 'y=2;', nl];
expected = ['x = [', repmat('a + 1, ', 1, count), '1];', nl, 'y = 2;', nl];
filewrite(fixtureFile, source);
smartindent(fixtureFile, 2, false, true);
formatted = strrep(fileread(fixtureFile, 'char', 'native'), char([13, 10]), nl);
asserts.istrue(isequal(formatted, expected));
%=============================================================================
