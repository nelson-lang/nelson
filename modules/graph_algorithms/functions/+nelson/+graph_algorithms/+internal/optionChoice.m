%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function value = optionChoice(value, name, choices)
  % Internal: lower-case value of a text option that must be one of choices.
  if isstring(value) && isscalar(value)
    value = char(value);
  end
  if ~ischar(value) || ~any(strcmpi(choices, value))
    error('Nelson:graph_algorithms:invalidOptionValue', _('Invalid value for option %s.'), name);
  end
  value = lower(value);
end
%=============================================================================
