%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function taken = modeButtonDownFilter(f, filter, point)
  % Whether the ButtonDownFilter of a mode takes the press at point (pixels
  % from the bottom-left corner of the figure) away from the mode: it gets the
  % object under the point and returns true to leave the press to that object,
  % whose ButtonDownFcn then runs.
  taken = false;
  if isempty(filter)
    return;
  end
  target = hittest(f, point);
  answer = runModeCallback(filter, target, []);
  taken = isscalar(answer) && (islogical(answer) || isnumeric(answer)) && logical(answer);
  if taken
    nelson.graphics.internal.figureMouseEvent(f, 'press', point, 'web');
    nelson.graphics.internal.figureMouseEvent(f, 'release', point, 'web');
  end
end
%=============================================================================
