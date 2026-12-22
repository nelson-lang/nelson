%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function r = clear_global_link_fixture(clearCommand)
  % r: value read after the assignment, seen as a local variable, listed by who
  global clearedLinkValue
  clearedLinkValue = 5;
  switch clearCommand
    case 'name'
      clear clearedLinkValue
    case 'all names'
      clear
    case 'variables'
      clear variables
    case 'regexp'
      clear -regexp ^clearedLink
    case 'clearvars'
      clearvars clearedLinkValue
    case 'eval'
      eval('clear clearedLinkValue');
  end
  clearedLinkValue = 6;
  clearedLinkValue(2) = 7;
  r = {clearedLinkValue, isvar('clearedLinkValue'), any(strcmp(who(), 'clearedLinkValue'))};
end
%=============================================================================
