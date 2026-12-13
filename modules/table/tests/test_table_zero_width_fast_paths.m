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
% tables without variables: construction, [A; B] and T(rows, ...) give the
% table that the general constructor and the vertcat and subsref methods give
%=============================================================================
A = table('Size', [10 0], 'VariableTypes', {});
assert_isequal(size(A), [10 0]);
assert_isequal(size(A.Properties.VariableNames), [1 0]);
assert_isequal(class(A.Properties.VariableTypes), 'string');
assert_isequal(size(A.Properties.VariableTypes), [1 0]);
assert_isequal(size(A.Properties.RowNames), [0 0]);
assert_isequal(A.Properties.DimensionNames, {'Row', 'Variables'});
assert_isequal(A.Properties.Description, '');
assert_isequal(fieldnames(A.Properties.CustomProperties), cell(0, 1));
B = table('VariableTypes', {}, 'Size', [3 0], 'VariableNames', {});
assert_isequal(size(B), [3 0]);
assert_istrue(isequal(B, table('Size', [3 0], 'VariableTypes', string.empty)));
assert_istrue(isequal(B, table('Size', [3 0], 'VariableTypes', {}, 'RowNames', {})));
Z = table("Size", [0 0], "VariableTypes", {});
assert_isequal(size(Z), [0 0]);
assert_istrue(isequal(struct(table('Size', [3 0])), struct(B)));
assert_istrue(isequal(table('Size', [0 0]), table()));
%=============================================================================
% arguments left to the general constructor
assert_checkerror('table(''Size'', [3 2]);', 'Size and VariableTypes must be specified together.', ...
  'Nelson:table:invalidSyntax:sizeVariableTypesSpecifiedTogether');
assert_checkerror('table(''Size'', [3 0], ''VariableTypes'', {}, ''VariableNames'', {''a''});', ...
  'VariableNames must match the number of variables.');
assert_checkerror('table(''Size'', [3 0], ''VariableTypes'', {''double''});', ...
  'VariableTypes must match the number of variables.');
assert_checkerror('table(''Size'', [3 0 1], ''VariableTypes'', {});', ...
  'Size must be two nonnegative integers: the number of rows and the number of variables.', ...
  'Nelson:table:invalidValue:sizeNonnegativeIntegers');
assert_checkerror('table(''Size'', [-1 0]);', ...
  'Size must be two nonnegative integers: the number of rows and the number of variables.', ...
  'Nelson:table:invalidValue:sizeNonnegativeIntegers');
T = table('Size', [3 0], 'VariableTypes', {}, 'RowNames', {'a'; 'b'; 'c'});
assert_isequal(T.Properties.RowNames, {'a'; 'b'; 'c'});
T = table('Size', [3 0], 'VariableTypes', {}, 'DimensionNames', {'R', 'V'});
assert_isequal(T.Properties.DimensionNames, {'R', 'V'});
%=============================================================================
% [A; B]: the first table gives the properties, the next ones the properties
% it leaves empty
A2 = A;
A2.Properties.Description = 'first';
B2 = B;
B2.Properties.Description = 'second';
R = [A2; B2];
assert_isequal(size(R), [13 0]);
assert_isequal(R.Properties.Description, 'first');
assert_istrue(isequal(R, vertcat(A2, B2)));
assert_istrue(isequal(struct(R), struct(vertcat(A2, B2))));
R = [Z; B2; A2];
assert_isequal(size(R), [13 0]);
assert_isequal(R.Properties.Description, 'second');
assert_istrue(isequal(R, vertcat(Z, B2, A2)));
assert_isequal(size([Z; Z]), [0 0]);
assert_isequal(size([A; Z]), [10 0]);
assert_checkerror('R = [A; table([1; 2])];', ...
  'All tables to be vertically concatenated must have identical variable names.');
assert_checkerror('R = vertcat(A, 5);', 'All inputs must be tables.');
%=============================================================================
% T(rows, ...): the table properties are kept
A3 = A;
A3.Properties.DimensionNames = {'R', 'V'};
A3.Properties.UserData = {1, 2};
R = A3([3 1 2 2], :);
assert_isequal(size(R), [4 0]);
assert_isequal(R.Properties.DimensionNames, {'R', 'V'});
assert_isequal(R.Properties.UserData, {1, 2});
assert_istrue(isequal(R, subsref(A3, substruct('()', {[3 1 2 2], ':'}))));
assert_istrue(isequal(struct(R), struct(subsref(A3, substruct('()', {[3 1 2 2], ':'})))));
assert_isequal(size(A3(:, :)), [10 0]);
assert_isequal(size(A3([], :)), [0 0]);
assert_isequal(size(A3(logical([1 0 1 0 0 0 0 0 0 1]), :)), [3 0]);
assert_isequal(size(A3(end, :)), [1 0]);
assert_checkerror('R = A3(11, :);', _('Row index exceeds table dimensions.'), 'Nelson:table:rowIndexOutOfRange');
assert_checkerror('R = A3(:, 1);', _('Variable index exceeds table dimensions.'), 'Nelson:table:varIndexOutOfRange');
%=============================================================================
T = table([1; 2; 3], 'VariableNames', {'x'});
T.Properties.Description = 'data';
T.Properties.VariableUnits = {'m'};
R = T([3 1], []);
assert_isequal(size(R), [2 0]);
assert_isequal(R.Properties.Description, 'data');
assert_isequal(size(R.Properties.VariableNames), [1 0]);
assert_isequal(size(R.Properties.VariableUnits), [1 0]);
assert_istrue(isequal(R, subsref(T, substruct('()', {[3 1], []}))));
assert_istrue(isequal(struct(R), struct(subsref(T, substruct('()', {[3 1], []})))));
assert_checkerror('R = T(4, []);', _('Row index exceeds table dimensions.'), 'Nelson:table:rowIndexOutOfRange');
%=============================================================================
