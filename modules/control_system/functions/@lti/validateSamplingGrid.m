%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function value = validateSamplingGrid(value)
  if isempty(value) && (isnumeric(value) || ischar(value))
    value = [];
    return
  end
  isValid = isstruct(value) && isscalar(value);
  if ~isValid || ~all(structfun(@(x) isscalar(x), value))
    error('Nelson:control_system:invalidSamplingGrid', 'A structure of scalar values is expected.');
  end
end
%=============================================================================
