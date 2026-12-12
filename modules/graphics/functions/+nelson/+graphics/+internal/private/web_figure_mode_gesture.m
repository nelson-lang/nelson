%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function response = web_figure_mode_gesture(f, ax, request)
  % The start ('modestart') and the end ('modeend') of a zoom, pan or rotation
  % gesture of the page in a mode with hooks. At the start the ButtonDownFilter
  % of the mode may take the press (the steps of that gesture are then left
  % aside), otherwise ActionPreCallback runs; ActionPostCallback runs at the end.
  % The callbacks get the figure and an event whose Axes is the axes.
  if any(strcmp(request.action, {'modemenu', 'modemotion'}))
    response = web_figure_mode_menu(f, request);
    return;
  end
  names = struct('zoom', 'ZoomObject', 'pan', 'PanObject', 'rotate', 'RotateObject');
  response = jsonencode(struct('filtered', false));
  if ~isfield(names, request.mode) || ~isappdata(f, names.(request.mode))
    return;
  end
  manager = getappdata(f, names.(request.mode));
  event = struct('Axes', ax);
  if strcmp(request.action, 'modestart')
    position = getpixelposition(f);
    point = [request.xFrac * position(3), (1 - request.yFrac) * position(4)];
    filtered = modeButtonDownFilter(f, manager.ButtonDownFilter, point);
    modeGestureFiltered(f, filtered);
    if filtered
      response = jsonencode(struct('filtered', true));
    else
      runModeCallback(manager.ActionPreCallback, f, event);
    end
  elseif modeGestureFiltered(f)
    modeGestureFiltered(f, false);
  else
    runModeCallback(manager.ActionPostCallback, f, event);
  end
end
%=============================================================================
