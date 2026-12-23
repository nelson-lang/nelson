%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function groups = groupFields(groups)
  % groups given as a cell array with two columns, as a structure
  if iscell(groups)
    names = cellfun(@char, groups(:, 2), 'UniformOutput', false);
    if isempty(names)
      groups = struct();
    else
      groups = cell2struct(groups(:, 1), names, 1);
    end
  end
end
%=============================================================================
