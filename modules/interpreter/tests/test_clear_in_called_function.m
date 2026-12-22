%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
addpath(fileparts(mfilename('fullpath')));
%=============================================================================
% 'clear' in a called function keeps the variables of the calling script
a = 1;
b = {2};
c = 'text';
r = clear_in_called_function_fixture('local', b, c);
asserts.isequal(r, 2);
asserts.isequal(exist('a', 'var'), 1);
asserts.isequal(a, 1);
asserts.isequal(b, {2});
asserts.isequal(c, 'text');
%=============================================================================
% a variable of the script cleared from a function is really cleared
clearedFromFunction = 3;
kept = 4;
r = clear_in_called_function_fixture('base');
asserts.isequal(r, 0);
asserts.isequal(kept, 4);
if evalin('base', 'exist(''kept'', ''var'')') == 1
  asserts.isequal(exist('clearedFromFunction', 'var'), 0);
end
%=============================================================================
x = 5;
y = 6;
clear x
asserts.isequal(exist('x', 'var'), 0);
asserts.isequal(y, 6);
%=============================================================================
