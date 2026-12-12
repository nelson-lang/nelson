%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function reportModeHooks(obj, mode)
  % Tells the figure whether its zoom, pan or rotation mode object has a
  % ButtonDownFilter, ActionPreCallback or ActionPostCallback: the page then
  % reports the start and the end of the gestures of that mode.
  if isempty(obj.FigureHandle) || ~isgraphics(obj.FigureHandle, 'figure')
    return;
  end
  hooked = ~isempty(obj.ButtonDownFilter) || ~isempty(obj.ActionPreCallback) || ...
    ~isempty(obj.ActionPostCallback);
  states = {'off', 'on'};
  nelson.graphics.internal.interactionMode(obj.FigureHandle, [mode 'Hooks'], states{1 + hooked});
end
%=============================================================================
