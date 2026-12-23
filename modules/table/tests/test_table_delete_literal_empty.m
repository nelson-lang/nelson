%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% a literal [] deletes rows and variables, another empty value does not
tables = {table([1; 2; 3], [4; 5; 6]), timetable(seconds([1; 2; 3]), [1; 2; 3], [4; 5; 6])};
for k = 1:numel(tables)
  A = tables{k};
  B = A;
  B(2, :) = [];
  asserts.isequal(size(B), [2 2]);
  B = A;
  B(:, 1) = [];
  asserts.isequal(size(B), [3 1]);
  B = A;
  B.Var1 = [];
  asserts.isequal(size(B), [3 1]);
  B = A;
  name = 'Var1';
  B.(name) = [];
  asserts.isequal(size(B), [3 1]);
  s = struct('a', {A});
  s.a.Var1 = [];
  s.a(2, :) = [];
  asserts.isequal(size(s.a), [2 1]);
  %
  e = [];
  asserts.istrue(fails(@() assignRows(A, e)));
  asserts.istrue(fails(@() assignVariables(A, e)));
  asserts.istrue(fails(@() assignName(A, e)));
  asserts.istrue(fails(@() assignDynamicName(A, e)));
  asserts.istrue(fails(@() assignNested(A, e)));
  asserts.istrue(fails(@() assignCall(A)));
  asserts.istrue(fails(@() assignElements(A, e)));
  asserts.istrue(fails(@() deleteElements(A)));
  B = A;
  B.Var1([]) = e;
  asserts.isequal(B, A);
end
%=============================================================================
msg = _('To assign to or create a variable in a table, the number of rows must match the height of the table.');
asserts.checkerror('e = []; T = table([1; 2; 3]); T(2, :) = e;', msg);
%=============================================================================
% deleting columns of a variable
for A = {table([1 2 3; 4 5 6], [7; 8]), timetable(seconds([1; 2]), [1 2 3; 4 5 6], [7; 8])}
  B = A{1};
  B.Var1(:, 2) = [];
  asserts.isequal(B.Var1, [1 3; 4 6]);
  asserts.isequal(B.Var2, [7; 8]);
  B = A{1};
  name = 'Var1';
  B.(name)(:, 2) = [];
  asserts.isequal(B.Var1, [1 3; 4 6]);
  B = A{1};
  B.Var1(:, 1:3) = [];
  asserts.isequal(size(B.Var1), [2 0]);
  asserts.istrue(fails(@() assignColumn(A{1}, [])));
  asserts.istrue(fails(@() deleteFirstRow(A{1})));
end
T = table({1 2; 3 4}, ["a" "b"; "c" "d"], hours([1 2; 3 4]));
T.Var1(:, 2) = [];
T.Var2(:, 2) = [];
T.Var3(:, 2) = [];
asserts.isequal(T, table({1; 3}, ["a"; "c"], hours([1; 3])));
%=============================================================================
% a direct call of subsasgn deletes
T = subsasgn(tables{1}, struct('type', '()', 'subs', {{2, ':'}}), []);
asserts.isequal(size(T), [2 2]);
%=============================================================================
function T = assignRows(T, value)
  T(2, :) = value;
end
%=============================================================================
function T = assignVariables(T, value)
  T(:, 1) = value;
end
%=============================================================================
function T = assignName(T, value)
  T.Var1 = value;
end
%=============================================================================
function T = assignDynamicName(T, value)
  name = 'Var1';
  T.(name) = value;
end
%=============================================================================
function s = assignNested(T, value)
  s.a = T;
  s.a.Var1 = value;
end
%=============================================================================
function T = assignCall(T)
  T.Var1 = zeros(0, 0);
end
%=============================================================================
function T = assignElements(T, value)
  T.Var1(:) = value;
end
%=============================================================================
function T = deleteElements(T)
  T.Var1(:) = [];
end
%=============================================================================
function T = assignColumn(T, value)
  T.Var1(:, 2) = value;
end
%=============================================================================
function T = deleteFirstRow(T)
  T.Var1(1, :) = [];
end
%=============================================================================
function tf = fails(f)
  tf = false;
  try
    f();
  catch
    tf = true;
  end
end
%=============================================================================
