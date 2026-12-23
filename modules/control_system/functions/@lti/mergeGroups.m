%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function groups = mergeGroups(left, leftCount, right, mode)
  % 'concat' shifts the indices of right, 'match' drops a group that differs
  switch mode
    case 'left'
      groups = left;
      return
    case 'right'
      groups = right;
      return
  end
  groups = left;
  if isempty(right)
    return
  end
  isCell = iscell(right) && (iscell(left) || isempty(left));
  groups = lti.groupFields(left);
  right = lti.groupFields(right);
  if isempty(groups)
    groups = struct();
  end
  names = fieldnames(right);
  for k = 1:numel(names)
    name = names{k};
    index = right.(name);
    if strcmp(mode, 'concat')
      index = index + leftCount;
      if isfield(groups, name)
        index = [groups.(name), index];
      end
      groups.(name) = index;
    elseif ~isfield(groups, name)
      groups.(name) = index;
    elseif ~isequal(groups.(name), index)
      groups = rmfield(groups, name);
    end
  end
  if isCell
    names = fieldnames(groups);
    groups = [struct2cell(groups), names];
  end
end
%=============================================================================
