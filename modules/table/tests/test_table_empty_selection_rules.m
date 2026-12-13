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
% T(rows, vars) selecting no variable or no row, string ":" subscripts and
% T(:, :) = []
%=============================================================================
T = table([1; 2; 3], [4; 5; 6], 'VariableNames', {'x', 'y'});
T.Properties.Description = 'with vars';
assert_isequal(size(table().Properties.VariableNames), [1 0]);
assert_isequal(size(table().Properties.VariableTypes), [1 0]);
%=============================================================================
% per-variable metadata set follows the selection, unset stays 0-by-0
R = T(:, []);
assert_isequal(size(R), [3 0]);
assert_isequal(R.Properties.Description, 'with vars');
assert_isequal(size(R.Properties.VariableUnits), [0 0]);
assert_isequal(size(R.Properties.VariableTypes), [1 0]);
TU = T;
TU.Properties.VariableUnits = {'m', 's'};
TU.Properties.VariableDescriptions = {'dx', 'dy'};
TU.Properties.VariableContinuity = {'continuous', 'step'};
R = TU(1:2, []);
assert_isequal(size(R), [2 0]);
assert_isequal(size(R.Properties.VariableUnits), [1 0]);
assert_isequal(size(R.Properties.VariableDescriptions), [1 0]);
assert_isequal(size(R.Properties.VariableContinuity), [1 0]);
R = R(:, []);
assert_isequal(size(R.Properties.VariableUnits), [1 0]);
A = table('Size', [10 0]);
R = A([3 1 2], :);
assert_isequal(size(R.Properties.VariableUnits), [0 0]);
%=============================================================================
% custom properties are kept
C1 = addprop(table('Size', [10 0]), 'Foo', 'table');
C1.Properties.CustomProperties.Foo = 12;
R = C1(1:2, :);
assert_isequal(size(R), [2 0]);
assert_isequal(R.Properties.CustomProperties.Foo, 12);
V1 = addprop(T, 'Vp', 'variable');
V1.Properties.CustomProperties.Vp = {'p1', 'p2'};
R = V1(1:2, []);
assert_isequal(R.Properties.CustomProperties.Vp, cell(1, 0));
R = V1(:, [2 1]);
assert_isequal(R.Properties.CustomProperties.Vp, {'p2', 'p1'});
%=============================================================================
% row names of a selection without rows
TR = T;
TR.Properties.RowNames = {'a', 'b', 'c'};
RN = table('Size', [2 0], 'RowNames', {'r1', 'r2'});
assert_isequal(size(subsref(RN([], :), substruct('.', 'Properties', '.', 'RowNames'))), [0 1]);
assert_isequal(size(subsref(RN(false(2, 1), :), substruct('.', 'Properties', '.', 'RowNames'))), [0 1]);
assert_isequal(size(subsref(RN({}, :), substruct('.', 'Properties', '.', 'RowNames'))), [0 1]);
assert_isequal(size(subsref(TR([], []), substruct('.', 'Properties', '.', 'RowNames'))), [0 1]);
TR0 = TR([], :);
assert_isequal(size(subsref(TR0(:, []), substruct('.', 'Properties', '.', 'RowNames'))), [0 1]);
assert_isequal(size(subsref(TR0(:, 1), substruct('.', 'Properties', '.', 'RowNames'))), [0 1]);
assert_isequal(size(subsref(T([], :), substruct('.', 'Properties', '.', 'RowNames'))), [0 0]);
assert_isequal(size(subsref(T(:, 1), substruct('.', 'Properties', '.', 'RowNames'))), [0 0]);
assert_isequal(size(subsref(T(':', :), substruct('.', 'Properties', '.', 'RowNames'))), [0 0]);
%=============================================================================
% a string ":" selects all rows or all variables (variables only with braces)
assert_istrue(isequal(T(":", :), T));
assert_istrue(isequal(T(:, ":"), T));
assert_istrue(isequal(T(":", ":"), T));
assert_istrue(isequal(T(":", 1), T(:, 1)));
assert_isequal(size(T(":", [])), [3 0]);
assert_istrue(isequal(TR(":", :), TR));
assert_isequal(size(A(":", :)), [10 0]);
assert_isequal(T{:, ":"}, [1 4; 2 5; 3 6]);
assert_isequal(T{1, ":"}, [1 4]);
assert_checkerror('T{":", 1}', _('Unrecognized table row name '':''.'), 'Nelson:table:notFound');
assert_checkerror('T([":", ":"], :)', _('Unrecognized table row name '':''.'), 'Nelson:table:notFound');
assert_checkerror('T({'':''}, :)', _('Unrecognized table row name '':''.'), 'Nelson:table:notFound');
%=============================================================================
% T(:, :) = [] deletes the rows
R = TU;
R(:, :) = [];
assert_isequal(size(R), [0 2]);
assert_isequal(R.Properties.VariableNames, {'x', 'y'});
assert_isequal(R.Properties.VariableUnits, {'m', 's'});
R = TR;
R(:, :) = [];
assert_isequal(size(R), [0 2]);
assert_isequal(size(R.Properties.RowNames), [0 1]);
R = [R; T];
assert_isequal(R.Properties.RowNames, {'Row1'; 'Row2'; 'Row3'});
R = table('Size', [3 0]);
R(:, :) = [];
assert_isequal(size(R), [0 0]);
R = TU;
R(:, 1:2) = [];
assert_isequal(size(R), [3 0]);
R = TU;
R(1:3, :) = [];
assert_isequal(size(R), [0 2]);
%=============================================================================
