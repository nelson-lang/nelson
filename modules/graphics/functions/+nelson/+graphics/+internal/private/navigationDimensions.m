%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function dimensions = navigationDimensions(ax, action, region)
  % The dimensions a pan or a zoom of an axes changes: its
  % InteractionOptions.LimitsDimensions ('xyz' for an axes without these
  % options), narrowed by the Motion of the zoom or pan mode (the axes own
  % one when set) when the figure is in the mode of that action; none where
  % that mode is not allowed in the axes. Outside the zoom, pan and rotation
  % modes, the Dimensions of the interaction of the gesture narrow it (region:
  % a zoom into a box).
  dimensions = 'xyz';
  try
    options = get(ax, 'InteractionOptions');
    dimensions = lower(char(options.LimitsDimensions));
  catch
    % an axes without these options navigates freely
  end
  [allowed, motion] = modeAllowsAxes(ax, action);
  if ~allowed
    dimensions = '';
    return;
  end
  kept = struct('horizontal', 'x', 'vertical', 'y', 'both', 'xyz');
  dimensions = dimensions(ismember(dimensions, kept.(motion)));
  modes = nelson.graphics.internal.interactionMode(ancestor(ax, 'figure'));
  if ~any(strcmp(modes.Mode, {'zoom', 'pan', 'rotate'}))
    kind = action;
    if nargin > 2 && region
      kind = 'regionzoom';
    end
    dimensions = dimensions(ismember(dimensions, interactionDimensions(ax, kind)));
  end
end
%=============================================================================
