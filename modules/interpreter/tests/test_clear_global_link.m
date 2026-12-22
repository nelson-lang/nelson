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
% After 'clear', a variable declared global is local again: the next assignment
% must not change the global variable.
%=============================================================================
addpath([nelsonroot(), '/modules/interpreter/tests/']);
%=============================================================================
% same script
global clearedLinkValue
clearedLinkValue = 5;
clear clearedLinkValue
asserts.isequal(exist('clearedLinkValue', 'var'), 0);
clearedLinkValue = 6;
asserts.isequal(clearedLinkValue, 6);
asserts.istrue(isvar('clearedLinkValue'));
asserts.istrue(any(strcmp(who(), 'clearedLinkValue')));
clear clearedLinkValue
global clearedLinkValue
asserts.isequal(clearedLinkValue, 5);
%=============================================================================
% a new declaration restores the link
clearedLinkValue = 8;
clear clearedLinkValue
global clearedLinkValue
asserts.isequal(clearedLinkValue, 8);
%=============================================================================
% 'clear' without a name also removes the link
clear
clearedLinkValue = 9;
asserts.istrue(isvar('clearedLinkValue'));
clear clearedLinkValue
global clearedLinkValue
asserts.isequal(clearedLinkValue, 8);
%=============================================================================
% reading a cleared name
clear clearedLinkValue
try
  clearedLinkRead = clearedLinkValue;
  clearedLinkError = false;
catch
  clearedLinkError = true;
end
asserts.istrue(clearedLinkError);
%=============================================================================
% the other global variables stay linked
global clearedLinkValue keptLinkValue
keptLinkValue = 1;
clear clearedLinkValue
keptLinkValue = 2;
clear keptLinkValue
global keptLinkValue
asserts.isequal(keptLinkValue, 2);
clear global keptLinkValue
%=============================================================================
% function
clearCommands = {'name', 'all names', 'variables', 'regexp', 'clearvars', 'eval'};
for k = 1:numel(clearCommands)
  r = clear_global_link_fixture(clearCommands{k});
  asserts.isequal(r, {[6, 7], true, true});
  global clearedLinkValue
  asserts.isequal(clearedLinkValue, 5);
end
clear global clearedLinkValue
%=============================================================================
