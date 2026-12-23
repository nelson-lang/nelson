%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function variable = variableForSampleTime(variable, Ts)
  isContinuous = any(strcmp(variable, {'s', 'p'}));
  if Ts == 0 && ~isContinuous
    variable = 's';
  elseif Ts ~= 0 && ~any(strcmp(variable, {'z', 'q', 'z^-1', 'q^-1'}))
    variable = 'z';
  end
end
%=============================================================================
