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
% [A; B]: variables matched by name in the order of A; A keeps its
% properties, the ones it leaves unset (empty Description and UserData,
% default dimension names, 0-by-0 per-variable metadata, empty custom
% properties) being taken from the next tables
%=============================================================================
T = table([1; 2; 3], [4; 5; 6], 'VariableNames', {'x', 'y'});
A = T;
A.Properties.Description = 'a';
B = T;
B.Properties.Description = 'b';
B.Properties.UserData = 7;
R = [T; A];
assert_isequal(R.Properties.Description, 'a');
R = [A; B];
assert_isequal(R.Properties.Description, 'a');
assert_isequal(R.Properties.UserData, 7);
R = [B; A];
assert_isequal(R.Properties.Description, 'b');
assert_isequal(R.Properties.UserData, 7);
assert_istrue(isequal(vertcat(A, B), [A; B]));
U = T;
U.Properties.UserData = {};
R = [U; B];
assert_isequal(R.Properties.UserData, 7);
%=============================================================================
N = T;
N.Properties.DimensionNames = {'R', 'V'};
N2 = T;
N2.Properties.DimensionNames = {'R2', 'V2'};
assert_isequal(subsref([T; N], substruct('.', 'Properties', '.', 'DimensionNames')), {'R', 'V'});
assert_isequal(subsref([N2; T; N], substruct('.', 'Properties', '.', 'DimensionNames')), {'R2', 'V2'});
%=============================================================================
TU = T;
TU.Properties.VariableUnits = {'m', 's'};
TU2 = T;
TU2.Properties.VariableUnits = {'', 'h'};
R = [T; TU];
assert_isequal(R.Properties.VariableUnits, {'m', 's'});
R = [TU2; TU];
assert_isequal(R.Properties.VariableUnits, {'', 'h'});
TD = T;
TD.Properties.VariableDescriptions = {'dx', 'dy'};
R = [T; TD];
assert_isequal(R.Properties.VariableDescriptions, {'dx', 'dy'});
TC = T;
TC.Properties.VariableContinuity = {'continuous', 'step'};
R = [T; TC];
assert_isequal(R.Properties.VariableContinuity, {'continuous', 'step'});
%=============================================================================
% variables in another order
R = [T; TU(:, [2 1])];
assert_isequal(R.Properties.VariableNames, {'x', 'y'});
assert_isequal(R.x, [1; 2; 3; 1; 2; 3]);
assert_isequal(R.y, [4; 5; 6; 4; 5; 6]);
assert_isequal(R.Properties.VariableUnits, {'m', 's'});
R = [TU(:, [2 1]); T];
assert_isequal(R.Properties.VariableNames, {'y', 'x'});
assert_isequal(R.Properties.VariableUnits, {'s', 'm'});
assert_isequal(R.y, [4; 5; 6; 4; 5; 6]);
%=============================================================================
% custom properties
C1 = addprop(T, 'Foo', 'table');
C1.Properties.CustomProperties.Foo = 12;
C2 = addprop(T, 'Foo', 'table');
C2.Properties.CustomProperties.Foo = 34;
C3 = addprop(T, 'Bar', 'table');
C3.Properties.CustomProperties.Bar = 'b';
CE = addprop(T, 'Foo', 'table');
R = [T; C1];
assert_isequal(R.Properties.CustomProperties.Foo, 12);
R = [C1; C2];
assert_isequal(R.Properties.CustomProperties.Foo, 12);
R = [CE; C2];
assert_isequal(R.Properties.CustomProperties.Foo, 34);
R = [C1; C3];
assert_isequal(fieldnames(R.Properties.CustomProperties), {'Foo'; 'Bar'});
assert_isequal(R.Properties.CustomProperties.Bar, 'b');
V2 = addprop(T, 'Vp', 'variable');
V2.Properties.CustomProperties.Vp = {'q1', 'q2'};
R = [T; V2(:, [2 1])];
assert_isequal(R.Properties.CustomProperties.Vp, {'q1', 'q2'});
R(:, 'y') = [];
assert_isequal(R.Properties.CustomProperties.Vp, {'q1'});
%=============================================================================
% a table without rows: its variables still have to match, its properties
% still count
E0 = T([], :);
E0.Properties.Description = 'e0';
R = [E0; T];
assert_isequal(size(R), [3 2]);
assert_isequal(R.Properties.Description, 'e0');
R = [T; E0];
assert_isequal(size(R), [3 2]);
assert_isequal(R.Properties.Description, 'e0');
W = table([7; 8], 'VariableNames', {'z'});
msg = 'All tables to be vertically concatenated must have identical variable names.';
assert_checkerror('[T([], :); W]', msg, 'Nelson:table:vertcatVariableNamesMismatch');
assert_checkerror('[W; T([], :)]', msg, 'Nelson:table:vertcatVariableNamesMismatch');
assert_checkerror('[T; T(:, 1)]', msg, 'Nelson:table:vertcatVariableNamesMismatch');
Z = table('Size', [3 0]);
assert_checkerror('[T; Z]', msg, 'Nelson:table:vertcatVariableNamesMismatch');
assert_checkerror('[Z; T]', msg, 'Nelson:table:vertcatVariableNamesMismatch');
%=============================================================================
% a table without variables nor rows adds no variable and no row names
Z0 = table();
Z0.Properties.Description = 'z';
R = [Z0; T];
assert_isequal(size(R), [3 2]);
assert_isequal(R.Properties.Description, 'z');
assert_isequal(size([T; table()]), [3 2]);
TR = T;
TR.Properties.RowNames = {'a', 'b', 'c'};
TR0 = TR([], :);
assert_isequal(size(TR0.Properties.RowNames), [0 1]);
R = [TR0; T];
assert_isequal(R.Properties.RowNames, {'Row1'; 'Row2'; 'Row3'});
RN = table('Size', [2 0], 'RowNames', {'r1', 'r2'});
RN0 = RN([], :);
assert_isequal(size(RN0.Properties.RowNames), [0 1]);
B3 = table('Size', [3 0]);
assert_isequal(size(subsref([RN0; B3], substruct('.', 'Properties', '.', 'RowNames'))), [0 0]);
assert_isequal(size(subsref([B3; RN0], substruct('.', 'Properties', '.', 'RowNames'))), [0 0]);
assert_isequal(size(subsref([RN0; RN0], substruct('.', 'Properties', '.', 'RowNames'))), [0 1]);
%=============================================================================
% tables without variables: the same result with or without the vertcat call
Z2 = table('Size', [0 0]);
Z2.Properties.Description = 'z2';
B2 = table('Size', [3 0]);
B2.Properties.Description = 'b2';
B2.Properties.DimensionNames = {'R', 'V'};
B2.Properties.UserData = 5;
R = [Z2; B2; B3];
assert_isequal(size(R), [6 0]);
assert_isequal(R.Properties.Description, 'z2');
assert_isequal(R.Properties.DimensionNames, {'R', 'V'});
assert_isequal(R.Properties.UserData, 5);
assert_istrue(isequal(struct(R), struct(vertcat(Z2, B2, B3))));
R = [B3; B2];
assert_isequal(R.Properties.Description, 'b2');
assert_istrue(isequal(struct(R), struct(vertcat(B3, B2))));
R = [TU(:, []); B3];
assert_isequal(size(R.Properties.VariableUnits), [1 0]);
R = [B3; TU(:, [])];
assert_isequal(size(R.Properties.VariableUnits), [1 0]);
%=============================================================================
