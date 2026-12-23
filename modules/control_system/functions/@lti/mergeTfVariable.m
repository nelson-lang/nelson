%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function variable = mergeTfVariable(left, right)
  variable = left.VariableValue;
  if strcmp(variable, right.VariableValue) || isstatic(right)
    return
  end
  % a variable other than the default one is preferred
  if isstatic(left) || any(strcmp(variable, {'s', 'z'})) || strcmp(right.VariableValue, 'z^-1')
    variable = right.VariableValue;
  end
end
%=============================================================================
