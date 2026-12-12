%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [allowed, motion] = modeAllowsAxes(ax, action)
  % Whether the zoom, pan or rotation of an axes is allowed while its figure is
  % in the mode of that action (setAllowAxesZoom and the like), and the motion
  % of that mode there ('both' when the figure is in another mode).
  allowed = true;
  motion = 'both';
  fig = ancestor(ax, 'figure');
  modes = nelson.graphics.internal.interactionMode(fig);
  if ~strcmp(modes.Mode, action)
    return;
  end
  options = nelson.graphics.internal.interactionMode(fig, 'AxesOptions', ax);
  names = struct('zoom', 'Zoom', 'pan', 'Pan', 'rotate', 'Rotate');
  allowed = options.([names.(action) 'Allowed']);
  if any(strcmp(action, {'zoom', 'pan'}))
    motion = modes.([names.(action) 'Motion']);
    own = options.([names.(action) 'Motion']){1};
    if ~isempty(own)
      motion = own;
    end
  end
end
%=============================================================================
