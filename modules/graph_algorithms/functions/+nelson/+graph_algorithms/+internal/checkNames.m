%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function names = checkNames(names)
  % Internal: validate node names and return them as an N-by-1 cellstr.
  if isstring(names)
    if any(ismissing(names(:)))
      error('Nelson:graph_algorithms:invalidNodeNames', _('Node names must be nonempty and unique.'));
    end
    names = cellstr(names);
  elseif ischar(names) && (isrow(names) || isempty(names))
    names = {names};
  end
  if ~iscellstr(names)
    error('Nelson:graph_algorithms:invalidNodeNames', _('Node names must be a cell array of character vectors or a string array.'));
  end
  names = names(:);
  if any(cellfun('isempty', names)) || numel(unique(names)) ~= numel(names)
    error('Nelson:graph_algorithms:invalidNodeNames', _('Node names must be nonempty and unique.'));
  end
end
%=============================================================================
