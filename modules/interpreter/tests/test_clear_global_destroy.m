%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <-- Short Description -->
% 'clear global' destroys the variable and unlinks the current scope.
% isglobal is true only for a variable declared global in the current scope.
%=============================================================================
addpath([nelsonroot(), '/modules/interpreter/tests/']);
%=============================================================================
% the next assignment is local
asserts.isequal(clear_global_destroy_fixture('name'), {true, false, []});
asserts.isequal(clear_global_destroy_fixture('all'), {true, false, []});
asserts.isequal(clear_global_destroy_fixture('clearvars'), {true, false, []});
%=============================================================================
% a calling function keeps its link
asserts.isequal(clear_global_destroy_fixture('callee'), {true, true, 6});
%=============================================================================
% script
global destroyedValue
destroyedValue = 5;
asserts.istrue(isglobal('destroyedValue'));
clear destroyedValue
destroyedValue = 6;
asserts.isfalse(isglobal('destroyedValue'));
clear destroyedValue
global destroyedValue
asserts.isequal(destroyedValue, 5);
clear global destroyedValue
destroyedValue = 7;
asserts.isfalse(isglobal('destroyedValue'));
asserts.isfalse(any(strcmp(who('global'), 'destroyedValue')));
%=============================================================================
% a function without the declaration does not see the link of its caller
function r = isGlobalInFunction()
  r = isglobal('destroyedValue');
end
clear destroyedValue
global destroyedValue
asserts.istrue(isglobal('destroyedValue'));
asserts.isfalse(isGlobalInFunction());
clear global destroyedValue
%=============================================================================
