%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% A function called by its name alone (s = whos;) sees the variables of the
% function or script that calls it, and its changes to them come back, as
% with name().
%=============================================================================
dir_test = [tempname(), '/'];
mkdir(dir_test);
writelines({'function r = bnw_getx()', '  r = evalin(''caller'', ''x'');', 'end'}, ...
  [dir_test, 'bnw_getx.m']);
writelines({'function r = bnw_setz()', '  assignin(''caller'', ''z'', 9);', '  r = 1;', 'end'}, ...
  [dir_test, 'bnw_setz.m']);
writelines({'function r = bnw_clearx()', '  evalin(''caller'', ''clear x'');', '  r = 0;', 'end'}, ...
  [dir_test, 'bnw_clearx.m']);
writelines({'function r = bnw_callerwho()', '  r = evalin(''caller'', ''who'');', 'end'}, ...
  [dir_test, 'bnw_callerwho.m']);
writelines({'function r = bnw_whos(a)', '  b = 2;', '  s = whos;', '  r = sort({s.name});', 'end'}, ...
  [dir_test, 'bnw_whos.m']);
writelines({'function r = bnw_who(a)', '  b = 2;', '  r = who;', 'end'}, [dir_test, 'bnw_who.m']);
writelines({'function r = bnw_guard(a)', '  if nargin > 1, narginchk(0, 1); end', '  x = a;', ...
  '  r = bnw_getx;', 'end'}, [dir_test, 'bnw_guard.m']);
writelines({'function r = bnw_own(a)', '  x = a;', '  r = bnw_callerwho;', 'end'}, [dir_test, 'bnw_own.m']);
writelines({'function r = bnw_local(a)', '  x = a;', '  r = [loc, loc + 1];', 'end', ...
  'function r = loc()', '  r = evalin(''caller'', ''x'');', 'end'}, [dir_test, 'bnw_local.m']);
writelines({'function r = bnw_none()', '  r = bnw_getx;', 'end'}, [dir_test, 'bnw_none.m']);
writelines({'function r = bnw_assign()', '  z = 1;', '  q = bnw_setz;', '  r = z + q;', 'end'}, ...
  [dir_test, 'bnw_assign.m']);
writelines({'function r = bnw_clear()', '  x = 1;', '  q = bnw_clearx;', ...
  '  r = [exist(''x'', ''var''), q];', 'end'}, [dir_test, 'bnw_clear.m']);
writelines({'function r = bnw_loop()', '  r = 0;', '  for k = 1:3', '    x = k;', '    r = r + bnw_getx;', ...
  '  end', 'end'}, [dir_test, 'bnw_loop.m']);
addpath(dir_test);
cleanup = onCleanup(@() rmpath(dir_test));
%=============================================================================
assert_isequal(bnw_whos(1), {'a', 'b'});
assert_isequal(bnw_who(1), {'a'; 'b'});
assert_isequal(bnw_guard(6), 6);
assert_isequal(bnw_own(1), {'a'; 'x'});
assert_isequal(bnw_local(4), [4 5]);
assert_isequal(bnw_assign(), 10);
assert_isequal(bnw_clear(), [0 0]);
assert_isequal(bnw_loop(), 6);
%=============================================================================
% a variable of the caller of the function is not one of its variables
x = 42;
assert_checkerror('bnw_none()', sprintf(_('Undefined variable: %s'), 'x'), 'Nelson:UndefinedVariable');
%=============================================================================
% a script sees a variable assigned on the same line
bnw_y = 2; s = whos; assert_istrue(any(strcmp({s.name}, 'bnw_y')));
bnw_w = 3; t = who; assert_istrue(any(strcmp(t, 'bnw_w')));
%=============================================================================
