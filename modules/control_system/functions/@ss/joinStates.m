%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = joinStates(sys, left, right)
  names = {'StateNameValue', 'StatePathValue', 'StateUnitValue'};
  for k = 1:numel(names)
    sys.(names{k}) = lti.mergeCellMetadata(left.(names{k}), size(left.A, 1), ...
      right.(names{k}), size(right.A, 1), 'concat');
  end
end
%=============================================================================
