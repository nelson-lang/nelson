%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function state = interactionModeEnable(fig, mode)
  % Whether the exploration mode of a figure is the given one, as a switch state.
  modes = nelson.graphics.internal.interactionMode(fig);
  if strcmp(modes.Mode, mode)
    state = nelson.lang.OnOffSwitchState.on;
  else
    state = nelson.lang.OnOffSwitchState.off;
  end
end
%=============================================================================
