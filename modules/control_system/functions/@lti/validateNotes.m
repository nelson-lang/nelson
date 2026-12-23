%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function value = validateNotes(value)
  if isstring(value)
    value = value(:);
    return
  end
  if isempty(value) && (ischar(value) || iscell(value) || isnumeric(value))
    value = [];
    return
  end
  if ischar(value)
    value = cellstr(value);
  end
  if ~iscellstr(value)
    error('Nelson:control_system:invalidType', '%s expected.', 'Text');
  end
  value = value(:);
end
%=============================================================================
