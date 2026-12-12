%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% A call of a function reads the local functions of its file from an index
% built once per file. A script run from that function still registers its
% own local functions in the caller's scope: they shadow the file's ones
% while it runs and give way to them when it returns.
%=============================================================================
dir_test = [tempname(), '/'];
mkdir(dir_test);
%=============================================================================
fid = fopen([dir_test, 'lfidx_main.m'], 'wt');
fprintf(fid, 'function r = lfidx_main()\n');
fprintf(fid, '  r = {};\n');
fprintf(fid, '  r{end + 1} = lfidx_helper();\n');
fprintf(fid, '  lfidx_script;\n');
fprintf(fid, '  r{end + 1} = fromScript;\n');
fprintf(fid, '  r{end + 1} = lfidx_helper();\n');
fprintf(fid, '  r{end + 1} = lfidx_fact(5);\n');
fprintf(fid, '  h = @lfidx_helper;\n');
fprintf(fid, '  r{end + 1} = h();\n');
fprintf(fid, '  r{end + 1} = lfidx_apply();\n');
fprintf(fid, '  r{end + 1} = sort(cellfun(@func2str, localfunctions(), ''UniformOutput'', false));\n');
fprintf(fid, 'end\n');
fprintf(fid, 'function r = lfidx_helper()\n');
fprintf(fid, '  r = ''main'';\n');
fprintf(fid, 'end\n');
fprintf(fid, 'function r = lfidx_fact(n)\n');
fprintf(fid, '  if n <= 1\n');
fprintf(fid, '    r = 1;\n');
fprintf(fid, '  else\n');
fprintf(fid, '    r = n * lfidx_fact(n - 1);\n');
fprintf(fid, '  end\n');
fprintf(fid, 'end\n');
fprintf(fid, 'function r = lfidx_apply()\n');
fprintf(fid, '  f = @(x) [lfidx_helper(), x];\n');
fprintf(fid, '  r = f(''!'');\n');
fprintf(fid, 'end\n');
fclose(fid);
%=============================================================================
fid = fopen([dir_test, 'lfidx_script.m'], 'wt');
fprintf(fid, 'fromScript = lfidx_helper();\n');
fprintf(fid, 'function r = lfidx_helper()\n');
fprintf(fid, '  r = ''script'';\n');
fprintf(fid, 'end\n');
fclose(fid);
%=============================================================================
addpath(dir_test);
cleanup = onCleanup(@() rmpath(dir_test));
r = lfidx_main();
assert_isequal(r{1}, 'main');
assert_isequal(r{2}, 'script');
assert_isequal(r{3}, 'main');
assert_isequal(r{4}, 120);
assert_isequal(r{5}, 'main');
assert_isequal(r{6}, 'main!');
assert_isequal(r{7}, {'lfidx_apply'; 'lfidx_fact'; 'lfidx_helper'});
%=============================================================================
% a local function is not visible outside its file
assert_istrue(isempty(which('lfidx_helper')));
assert_checkerror('lfidx_helper()', _('Undefined variable or function: lfidx_helper'));
%=============================================================================
