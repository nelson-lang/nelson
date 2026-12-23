%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function value = validateGroup(value, count)
  % structure with one field of channel indices per group, [] without group
  % a cell array with one row {indices, name} per group is kept as it is
  if isempty(value) && (isnumeric(value) || iscell(value))
    value = [];
    return
  end
  if iscell(value) && size(value, 2) == 2 && all(cellfun(@(x) ischar(x) || isStringScalar(x), value(:, 2)))
    names = cellfun(@char, value(:, 2), 'UniformOutput', false);
    if numel(unique(names)) == numel(names)
      lti.validateGroup(lti.groupFields(value), count);
      return
    end
  end
  if ~isstruct(value) || ~isscalar(value)
    error('Nelson:control_system:invalidGroup', 'A structure of channel indices is expected.');
  end
  names = fieldnames(value);
  for k = 1:numel(names)
    index = value.(names{k});
    if isempty(index) && isnumeric(index)
      value = rmfield(value, names{k});
      continue
    end
    if ~isnumeric(index) || ~isrow(index) || ~isreal(index) || any(index < 1) || any(index > count) ...
        || any(index ~= fix(index)) || numel(unique(index)) ~= numel(index)
      error('Nelson:control_system:invalidGroup', 'A structure of channel indices is expected.');
    end
  end
  if isempty(fieldnames(value))
    value = [];
  end
end
%=============================================================================
