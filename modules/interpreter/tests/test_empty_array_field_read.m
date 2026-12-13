%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--REUSE PROCESS-->
% A field read from an empty struct or object array gives no value where one is needed.
%=============================================================================
WORK = [tempdir(), 'empty_field_read_', createGUID()];
mkdir(WORK);
filewrite([WORK, '/EmptyReadValue.m'], ["classdef EmptyReadValue"; "  properties"; "    p = 0;"; "  end"; "end"]);
addpath(WORK);
%=============================================================================
s = struct('a', {});
oe = EmptyReadValue.empty();
msg = '';
try
  x = s.a;
catch err
  msg = err.message;
end
asserts.isequal(msg, _('Empty expression!'));
msg = '';
try
  y = s.('a') + 1;
catch err
  msg = err.message;
end
asserts.isequal(msg, _('Empty expression!'));
msg = '';
try
  x = oe.p;
catch err
  msg = err.message;
end
asserts.isequal(msg, _('Empty expression!'));
msg = '';
try
  x = s(1:0).a;
catch err
  msg = err.message;
end
asserts.isequal(msg, _('Empty expression!'));
asserts.checkerror('x = s.a;', _('Empty expression!'));
asserts.checkerror('x = oe.p;', _('Empty expression!'));
%=============================================================================
% list and statement forms give an empty list
asserts.istrue(isempty([s.a]));
asserts.istrue(isempty({oe.p}));
clear ans
s.a;
oe.p;
asserts.isfalse(isvar('ans'));
%=============================================================================
% non-empty arrays give their first value, assignments still grow an empty array
r = struct('a', {1, 2});
x = r.a;
asserts.isequal(x, 1);
o = [EmptyReadValue, EmptyReadValue];
o(2).p = 4;
x = o.p;
asserts.isequal(x, 0);
t = struct('a', {});
t(1).a = 5;
asserts.isequal(t.a, 5);
w = struct('k', {});
w(1).k.m = 2;
asserts.isequal(w.k.m, 2);
%=============================================================================
rmpath(WORK);
clear s oe o r t w x y msg err EmptyReadValue
rmdir(WORK, 's');
%=============================================================================
