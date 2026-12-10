%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function specs = exploration_tool_specs()
  % the exploration tools of the figure toolbar, from left to right: tag, tooltip,
  % icon, and the callbacks that turn the mode on and off
  specs = {
    'Exploration.ZoomIn', 'Zoom In', 'zoomin', ...
    @(src, ~) exploration_zoom(src, 'in'), ...
    @(src, ~) zoom(ancestor(src, 'figure'), 'off');
    'Exploration.ZoomOut', 'Zoom Out', 'zoomout', ...
    @(src, ~) exploration_zoom(src, 'out'), ...
    @(src, ~) zoom(ancestor(src, 'figure'), 'off');
    'Exploration.Pan', 'Pan', 'pan', ...
    @(src, ~) pan(ancestor(src, 'figure'), 'on'), @(src, ~) pan(ancestor(src, 'figure'), 'off');
    'Exploration.Rotate', 'Rotate 3D', 'rotate', ...
    @(src, ~) rotate3d(ancestor(src, 'figure'), 'on'), ...
    @(src, ~) rotate3d(ancestor(src, 'figure'), 'off');
    'Exploration.DataCursor', 'Data Cursor', 'datacursor', ...
    @(src, ~) datacursormode(ancestor(src, 'figure'), 'on'), ...
    @(src, ~) datacursormode(ancestor(src, 'figure'), 'off');
    'Exploration.Brushing', 'Brush/Select Data', 'brush', ...
    @(src, ~) brush(ancestor(src, 'figure'), 'on'), @(src, ~) brush(ancestor(src, 'figure'), 'off')};
end
%=============================================================================
function exploration_zoom(src, direction)
  z = zoom(ancestor(src, 'figure'));
  z.Direction = direction;
  z.Enable = 'on';
end
%=============================================================================
