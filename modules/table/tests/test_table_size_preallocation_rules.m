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
% table('Size', sz, ...): a table without variables needs no VariableTypes,
% sz holds two nonnegative integers, and no data variable goes with it
%=============================================================================
T = table('Size', [3 0]);
assert_isequal(size(T), [3 0]);
assert_isequal(size(T.Properties.VariableNames), [1 0]);
assert_isequal(size(T.Properties.VariableTypes), [1 0]);
assert_isequal(class(T.Properties.VariableTypes), 'string');
assert_isequal(size(table('Size', [0 0])), [0 0]);
assert_isequal(size(table('Size', [3 0], 'VariableNames', {})), [3 0]);
T = table('Size', [3 0], 'RowNames', {'a', 'b', 'c'});
assert_isequal(T.Properties.RowNames, {'a'; 'b'; 'c'});
T = table('Size', [3 0], 'DimensionNames', {'R', 'V'});
assert_isequal(T.Properties.DimensionNames, {'R', 'V'});
assert_isequal(size(table('Size', int8([3 0]), 'VariableTypes', {})), [3 0]);
assert_isequal(size(table('Size', single([2 0]))), [2 0]);
assert_isequal(size(table('Size', [3; 0], 'VariableTypes', {})), [3 0]);
assert_isequal(height(table('Size', [1e6 0])), 1e6);
T = table('Size', [2 1], 'VariableTypes', {'double'}, 'RowNames', {'a', 'b'});
assert_isequal(T.Properties.RowNames, {'a'; 'b'});
%=============================================================================
msg = 'Size and VariableTypes must be specified together.';
id = 'Nelson:table:invalidSyntax:sizeVariableTypesSpecifiedTogether';
assert_checkerror('table(''Size'', [3 2]);', msg, id);
assert_checkerror('table(''VariableTypes'', {''double''});', msg, id);
assert_checkerror('table(''VariableTypes'', {});', msg, id);
%=============================================================================
msg = 'Size must be two nonnegative integers: the number of rows and the number of variables.';
id = 'Nelson:table:invalidValue:sizeNonnegativeIntegers';
assert_checkerror('table(''Size'', [-1 0], ''VariableTypes'', {});', msg, id);
assert_checkerror('table(''Size'', [2 -1], ''VariableTypes'', {});', msg, id);
assert_checkerror('table(''Size'', [2.5 0], ''VariableTypes'', {});', msg, id);
assert_checkerror('table(''Size'', [2 0.5], ''VariableTypes'', {});', msg, id);
assert_checkerror('table(''Size'', [NaN 0], ''VariableTypes'', {});', msg, id);
assert_checkerror('table(''Size'', [Inf 0], ''VariableTypes'', {});', msg, id);
assert_checkerror('table(''Size'', [true false], ''VariableTypes'', {});', msg, id);
assert_checkerror('table(''Size'', [3+1i 0], ''VariableTypes'', {});', msg, id);
assert_checkerror('table(''Size'', [], ''VariableTypes'', {});', msg, id);
assert_checkerror('table(''Size'', 3, ''VariableTypes'', {});', msg, id);
assert_checkerror('table(''Size'', [3 0 1], ''VariableTypes'', {});', msg, id);
assert_checkerror('table(''Size'', ''ab'', ''VariableTypes'', {});', msg, id);
assert_checkerror('table(''Size'', [-1 0]);', msg, id);
%=============================================================================
msg = 'Size and VariableTypes cannot be combined with data variables.';
id = 'Nelson:table:invalidSyntax:sizeWithDataVariables';
assert_checkerror('table([1; 2; 3], ''Size'', [2 0], ''VariableTypes'', {});', msg, id);
assert_checkerror('table([1; 2; 3], ''Size'', [3 1], ''VariableTypes'', {''double''});', msg, id);
assert_checkerror('table([1; 2; 3], ''VariableTypes'', {''double''});', msg, id);
assert_checkerror('table(''Size'', [2 0], ''VariableTypes'', {}, [1; 2]);', msg, id);
%=============================================================================
