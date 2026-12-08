%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function value = interactionOptionsMember(value, choices, name)
  % one of the choices, kept as a string scalar
  if ((ischar(value) && isrow(value)) || (isstring(value) && isscalar(value))) ...
      && any(strcmp(lower(char(value)), choices))
    value = string(lower(char(value)));
    return
  end
  error('Nelson:graphics:invalidInteractionOption', ...
    sprintf(_('%s must be one of: %s.'), name, strjoin(choices, ', ')));
end
%=============================================================================
