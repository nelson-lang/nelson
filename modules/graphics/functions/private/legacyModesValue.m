%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function state = legacyModesValue(current, value)
  % The UseLegacyExplorationModes of a mode object set to value: once on, it
  % cannot be turned off.
  state = interactionOptionsOnOff(value, 'UseLegacyExplorationModes');
  if current == nelson.lang.OnOffSwitchState.on && state == nelson.lang.OnOffSwitchState.off
    error('Nelson:graphics:legacyModesKept', 'Legacy exploration modes stay on once enabled on a figure.');
  end
end
%=============================================================================
