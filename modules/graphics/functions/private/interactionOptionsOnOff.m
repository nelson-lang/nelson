%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function value = interactionOptionsOnOff(value, name)
  % 'on'/'off', true/false or a switch state, kept as a switch state
  if isa(value, 'nelson.lang.OnOffSwitchState') && isscalar(value)
    return
  end
  state = switchFlag(value);
  if isempty(state)
    error('Nelson:graphics:invalidInteractionOption', ...
      sprintf(_('%s must be ''on'' or ''off''.'), name));
  end
  if state
    value = nelson.lang.OnOffSwitchState.on;
  else
    value = nelson.lang.OnOffSwitchState.off;
  end
end
%=============================================================================
function state = switchFlag(value)
  % true for 'on'/true/1, false for 'off'/false/0, [] otherwise
  if (ischar(value) && isrow(value)) || (isstring(value) && isscalar(value))
    state = logical(find(strcmpi(char(value), {'off', 'on'})) - 1);
  elseif isZeroOrOne(value)
    state = logical(value);
  else
    state = [];
  end
end
%=============================================================================
function tf = isZeroOrOne(value)
  tf = (islogical(value) || isnumeric(value)) && isscalar(value) && isreal(value) ...
    && (value == 0 || value == 1);
end
%=============================================================================
