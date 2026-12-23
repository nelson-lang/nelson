%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function name = resolvePropertyName(value, supported)
  % full name of a property given by its first letters, in any case
  value = lti.validateTextScalar('Name', value);
  isMatch = strcmpi(supported, value);
  if ~any(isMatch)
    isMatch = strncmpi(supported, value, length(value));
  end
  if sum(isMatch) == 0
    error('Nelson:control_system:unknownParameter', '"%s" is not a recognized parameter.', value);
  end
  if sum(isMatch) > 1
    % Frequency is chosen before FrequencyUnit
    names = supported(isMatch);
    [~, shortest] = min(cellfun(@length, names));
    if all(strncmp(names, names{shortest}, length(names{shortest})))
      name = names{shortest};
      return
    end
    error('Nelson:control_system:ambiguousParameter', '"%s" matches multiple parameters.', value);
  end
  name = supported{find(isMatch, 1)};
end
%=============================================================================
