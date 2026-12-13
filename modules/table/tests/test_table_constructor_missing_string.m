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
% table(S, ...): a scalar missing string is a variable, not an option name.
%=============================================================================
T = table(string(missing), 'VariableNames', {'Lab'});
assert_isequal(height(T), 1);
assert_isequal(T.Properties.VariableNames, {'Lab'});
assert_isequal(class(T.Lab), 'string');
assert_istrue(ismissing(T.Lab));
%=============================================================================
T = table(string(missing));
assert_isequal(width(T), 1);
assert_istrue(ismissing(T{1, 1}));
%=============================================================================
A = table(["x"; "y"], 'VariableNames', {'Lab'});
B = [A; table(string(missing), 'VariableNames', {'Lab'})];
assert_isequal(height(B), 3);
assert_isequal(ismissing(B.Lab), [false; false; true]);
%=============================================================================
