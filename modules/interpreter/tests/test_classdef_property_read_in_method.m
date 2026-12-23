%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--REUSE PROCESS-->
addpath([modulepath('interpreter', 'tests'), '/classdef']);
names = {'ClassdefPropertyReadBase', 'ClassdefPropertyReadDerived'};
for k = 1:2
  obj = feval(names{k});
  % a method reads an indexed property without the subsref of the class
  asserts.isequal(second(obj), 2);
  asserts.isequal(lastValue(obj), 3);
  asserts.checkerror('obj.Values', 'subsref called.');
  % end is found in the parent class too
  asserts.isequal(obj(end), 3);
end
%=============================================================================
% a method called without output can assign the variable of its caller
asserts.isequal(changedInFunction(), 8);
%=============================================================================
function res = changedInFunction()
  obj = ClassdefPropertyReadDerived();
  change(obj, [7 8]);
  res = obj(end);
end
%=============================================================================
