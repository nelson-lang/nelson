%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function value = validateChannelText(sys, name, value)
  % A column with one text per input, output or state, {} when all are empty.
  % A single name is numbered when there are several inputs or outputs.
  if isempty(value) && (iscell(value) || ischar(value) || isa(value, 'double'))
    value = {};
    return
  end
  if (ischar(value) && size(value, 1) == 1) || isstring(value)
    value = cellstr(value);
  end
  count = lti.channelCount(sys, name);
  isNumbered = any(strcmp(name, {'InputName', 'OutputName'}));
  if ~iscell(value) || ~all(cellfun(@(x) ischar(x) && (isempty(x) || size(x, 1) == 1), value(:)))
    error('Nelson:control_system:invalidType', '%s expected.', 'Text for each channel');
  end
  if isNumbered && isscalar(value) && count > 1 && ~isempty(value{1})
    value = arrayfun(@(k) sprintf('%s(%d)', value{1}, k), (1:count)', 'UniformOutput', false);
  end
  if numel(value) ~= count && ~all(cellfun(@isempty, value(:)))
    error('Nelson:control_system:invalidType', '%s expected.', sprintf('%d texts', count));
  end
  value = value(:);
  if all(cellfun(@isempty, value))
    value = {};
  end
end
%=============================================================================
