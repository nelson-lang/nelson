%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function txt = delayText(sys, delay)
  % factor written before a channel that has a time delay
  if delay == 0
    txt = '';
  elseif sys.Ts == 0
    txt = ['exp(-', num2str(delay), '*', sys.VariableValue, ') * '];
  elseif any(strcmp(sys.VariableValue, {'q', 'q^-1'}))
    txt = ['q^(-', num2str(delay), ') * '];
  else
    txt = ['z^(-', num2str(delay), ') * '];
  end
end
%=============================================================================
