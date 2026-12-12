%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = cameratoolbar(varargin)
  % cameratoolbar, cameratoolbar(fig): shows the camera toolbar of the figure
  % cameratoolbar(fig, action) with action 'Show', 'Hide', 'Toggle', 'Close', 'NoReset',
  %   'ResetCamera', 'ResetSceneLight', 'ResetCameraAndSceneLight', 'ResetTarget'
  % cameratoolbar(fig, 'SetMode', mode), cameratoolbar(fig, 'SetCoordSys', axis)
  % value = cameratoolbar(fig, 'GetMode' | 'GetCoordSys' | 'GetVisible')
  % h = cameratoolbar(...) returns the toolbar
  nargoutchk(0, 1);
  narginchk(0, 3);
  args = convertStringToCharArgs(varargin);
  if ~isempty(args) && isscalar(args{1}) && isgraphics(args{1}, 'figure')
    fig = args{1};
    args(1) = [];
  else
    fig = gcf();
  end
  if isempty(args)
    action = 'show';
  elseif ischar(args{1})
    action = lower(args{1});
  else
    error('Nelson:cameratoolbar:unknownAction', 'Unknown camera toolbar action.');
  end
  [result, hasResult] = cameraToolbarAction(fig, action, args(2:end));
  if nargout > 0 || hasResult
    if ~hasResult
      result = cameraToolbarHandle(fig);
    end
    varargout{1} = result;
  end
end
%=============================================================================
function [result, hasResult] = cameraToolbarAction(fig, action, values)
  % the actions that read a value, then those that change the toolbar or the camera
  getters = {'getmode', @getMode; 'getcoordsys', @getCoordSys; 'getvisible', @toolbarVisible};
  k = find(strcmp(getters(:, 1), action));
  if ~isempty(k)
    result = getters{k, 2}(fig);
    hasResult = true;
    return
  end
  result = [];
  hasResult = false;
  setters = {'show', @(f) setToolbarVisible(f, 'on'); 'noreset', @(f) setToolbarVisible(f, 'on'); ...
    'hide', @(f) setToolbarVisible(f, 'off'); ...
    'toggle', @(f) setToolbarVisible(f, onOff(~toolbarVisible(f))); 'close', @closeToolbar; ...
    'setmode', @(f) setMode(f, actionValue(values)); ...
    'setcoordsys', @(f) setCoordSys(f, lower(actionValue(values))); ...
    'resetcamera', @resetCamera; 'resetscenelight', @resetSceneLight; ...
    'resetcameraandscenelight', @(f) pushClicked(f, 'reset'); 'resettarget', @resetTarget};
  k = find(strcmp(setters(:, 1), action));
  if isempty(k)
    error('Nelson:cameratoolbar:unknownAction', 'Unknown camera toolbar action.');
  end
  feval(setters{k, 2}, fig);
end
%=============================================================================
function mode = getMode(fig)
  state = cameraState(fig);
  mode = state.Mode;
end
%=============================================================================
function coordsys = getCoordSys(fig)
  state = cameraState(fig);
  coordsys = state.CoordSys;
end
%=============================================================================
function resetTarget(fig)
  ax = cameraAxes(fig);
  if ~isempty(ax)
    ax.CameraTargetMode = 'auto';
  end
end
%=============================================================================
function value = actionValue(values)
  if isempty(values) || ~ischar(values{1})
    error('Nelson:cameratoolbar:valueExpected', 'Text value expected for this action.');
  end
  value = values{1};
end
%=============================================================================
function state = cameraState(fig)
  % mode and principal axis of the figure; '' is no mode
  state = getappdata(fig, 'CameraToolbarState');
  if isempty(state)
    state = struct('Mode', '', 'CoordSys', 'z', 'Toolbar', [], 'Saved', [], 'Drag', []);
  end
end
%=============================================================================
function setCameraState(fig, state)
  setappdata(fig, 'CameraToolbarState', state);
end
%=============================================================================
function h = cameraToolbarHandle(fig)
  state = cameraState(fig);
  h = state.Toolbar;
  if isempty(h) || ~isgraphics(h)
    h = createToolbar(fig);
  end
end
%=============================================================================
function tf = toolbarVisible(fig)
  h = cameraState(fig).Toolbar;
  tf = ~isempty(h) && isgraphics(h) && strcmp(char(h.Visible), 'on');
end
%=============================================================================
function setToolbarVisible(fig, visible)
  h = cameraToolbarHandle(fig);
  h.Visible = visible;
end
%=============================================================================
function closeToolbar(fig)
  setMode(fig, '');
  state = cameraState(fig);
  if ~isempty(state.Toolbar) && isgraphics(state.Toolbar)
    delete(state.Toolbar);
  end
  state.Toolbar = [];
  setCameraState(fig, state);
end
%=============================================================================
function h = createToolbar(fig)
  % camera modes, principal axes, then the scene light, projection and reset tools
  h = uitoolbar(fig, 'Tag', 'CameraToolBar', 'HandleVisibility', 'off');
  modes = {'orbit', 'Orbit Camera'; 'orbitscenelight', 'Orbit Scene Light'; ...
    'pan', 'Pan/Tilt Camera'; 'dollyhv', 'Move Camera Horizontally/Vertically'; ...
    'dollyfb', 'Move Camera Forward/Back'; 'zoom', 'Zoom Camera'; 'roll', 'Roll Camera'};
  for k = 1:size(modes, 1)
    uitoggletool(h, 'Tag', modes{k, 1}, 'Tooltip', modes{k, 2}, ...
      'Icon', ['camera-', modes{k, 1}], 'HandleVisibility', 'off', ...
      'ClickedCallback', @(src, evt) modeClicked(fig, src));
  end
  axesTools = {'x', 'Principal Axis X'; 'y', 'Principal Axis Y'; 'z', 'Principal Axis Z'; ...
    'none', 'No Principal Axis'};
  for k = 1:size(axesTools, 1)
    uitoggletool(h, 'Tag', axesTools{k, 1}, 'Tooltip', axesTools{k, 2}, ...
      'Icon', ['camera-', axesTools{k, 1}], 'Separator', onOff(k == 1), ...
      'HandleVisibility', 'off', 'ClickedCallback', @(src, evt) setCoordSys(fig, src.Tag));
  end
  pushTools = {'togglescenelight', 'Toggle Scene Light', 'scenelight', true; ...
    'orthographic', 'Orthographic Projection', 'orthographic', true; ...
    'perspective', 'Perspective Projection', 'perspective', false; ...
    'reset', 'Reset Camera and Scene Light', 'reset', true; ...
    'stopmoving', 'Stop Camera/Light Motion', 'stop', false};
  for k = 1:size(pushTools, 1)
    uipushtool(h, 'Tag', pushTools{k, 1}, 'Tooltip', pushTools{k, 2}, ...
      'Icon', ['camera-', pushTools{k, 3}], 'Separator', onOff(pushTools{k, 4}), ...
      'HandleVisibility', 'off', 'ClickedCallback', @(src, evt) pushClicked(fig, src.Tag));
  end
  state = cameraState(fig);
  state.Toolbar = h;
  setCameraState(fig, state);
  syncToolStates(fig);
end
%=============================================================================
function modeClicked(fig, tool)
  if strcmp(char(tool.State), 'on')
    setMode(fig, tool.Tag);
  else
    setMode(fig, '');
  end
end
%=============================================================================
function pushClicked(fig, tag)
  ax = cameraAxes(fig);
  switch tag
    case 'togglescenelight'
      toggleSceneLight(fig, ax);
    case {'orthographic', 'perspective'}
      if ~isempty(ax)
        ax.Projection = tag;
      end
    case 'reset'
      resetCamera(fig);
      resetSceneLight(fig);
    otherwise
      % the camera never keeps moving after a drag: nothing to stop
  end
end
%=============================================================================
function setMode(fig, mode)
  % a camera mode drives the drags of the figure; '' or 'nomode' gives them back
  if strcmpi(mode, 'nomode')
    mode = '';
  end
  state = cameraState(fig);
  wasActive = ~isempty(state.Saved);
  state.Mode = mode;
  active = ~isempty(mode);
  if active && ~wasActive
    state.Saved = takeOverFigure(fig);
  elseif ~active && wasActive
    giveBackFigure(fig, state.Saved);
    state.Saved = [];
  end
  setCameraState(fig, state);
  if active
    ax = cameraAxes(fig);
    if ~isempty(ax)
      % a fixed view angle keeps the scene size while the camera moves
      ax.CameraViewAngleMode = 'manual';
    end
  end
  syncToolStates(fig);
end
%=============================================================================
function setCoordSys(fig, coordsys)
  if ~any(strcmp(coordsys, {'x', 'y', 'z', 'none'}))
    error('Nelson:cameratoolbar:invalidCoordSys', 'Principal axis must be ''x'', ''y'', ''z'' or ''none''.');
  end
  state = cameraState(fig);
  state.CoordSys = coordsys;
  setCameraState(fig, state);
  syncToolStates(fig);
end
%=============================================================================
function syncToolStates(fig)
  % one pressed tool for the mode, one for the principal axis
  state = cameraState(fig);
  if isempty(state.Toolbar) || ~isgraphics(state.Toolbar)
    return
  end
  tools = allchild(state.Toolbar);
  for k = 1:numel(tools)
    if isprop(tools(k), 'State')
      on = strcmp(tools(k).Tag, state.Mode) || strcmp(tools(k).Tag, state.CoordSys);
      tools(k).State = onOff(on);
    end
  end
end
%=============================================================================
function saved = takeOverFigure(fig)
  % the figure callbacks and the default axes interactions are kept for later
  saved.WindowButtonDownFcn = fig.WindowButtonDownFcn;
  saved.WindowButtonMotionFcn = fig.WindowButtonMotionFcn;
  saved.WindowButtonUpFcn = fig.WindowButtonUpFcn;
  saved.Axes = findobj(fig, 'Type', 'axes');
  for k = 1:numel(saved.Axes)
    disableDefaultInteractivity(saved.Axes(k));
  end
  % the motion callback stays set, so the window sends every move of a drag
  fig.WindowButtonDownFcn = @(src, evt) cameraPress(fig);
  fig.WindowButtonMotionFcn = @(src, evt) cameraDrag(fig);
  fig.WindowButtonUpFcn = @(src, evt) cameraRelease(fig);
end
%=============================================================================
function giveBackFigure(fig, saved)
  if ~isgraphics(fig)
    return
  end
  fig.WindowButtonDownFcn = saved.WindowButtonDownFcn;
  fig.WindowButtonMotionFcn = saved.WindowButtonMotionFcn;
  fig.WindowButtonUpFcn = saved.WindowButtonUpFcn;
  for k = 1:numel(saved.Axes)
    if isgraphics(saved.Axes(k))
      enableDefaultInteractivity(saved.Axes(k));
    end
  end
end
%=============================================================================
function cameraPress(fig)
  state = cameraState(fig);
  state.Drag = fig.CurrentPoint;
  setCameraState(fig, state);
end
%=============================================================================
function cameraRelease(fig)
  state = cameraState(fig);
  state.Drag = [];
  setCameraState(fig, state);
end
%=============================================================================
function cameraDrag(fig)
  state = cameraState(fig);
  ax = cameraAxes(fig);
  if isempty(state.Drag) || isempty(ax)
    return
  end
  point = fig.CurrentPoint;
  delta = point - state.Drag;
  state.Drag = point;
  setCameraState(fig, state);
  cameraMove(fig, ax, state, delta);
end
%=============================================================================
function cameraMove(fig, ax, state, delta)
  % a pixel of drag turns by half a degree, or moves by its share of the figure
  dx = delta(1);
  dy = delta(2);
  [frame, coordsys] = cameraFrame(state.CoordSys);
  figureSize = max(fig.Position(3:4), 1);
  switch state.Mode
    case 'orbit'
      camorbit(ax, -dx / 2, -dy / 2, frame, coordsys);
    case 'orbitscenelight'
      orbitSceneLight(fig, ax, dx / 2, dy / 2);
    case 'pan'
      campan(ax, -dx / 2, -dy / 2, frame, coordsys);
    case 'dollyhv'
      camdolly(ax, -2 * dx / figureSize(1), -2 * dy / figureSize(2), 0, 'movetarget', 'normalized');
    case {'dollyfb', 'walk'}
      camdolly(ax, 0, 0, 2 * dy / figureSize(2), 'fixtarget', 'normalized');
    case 'zoom'
      camzoom(ax, 2 ^ (dy / 100));
    case 'roll'
      camroll(ax, dx / 2);
    otherwise
      % an unknown mode name is kept but moves nothing
  end
end
%=============================================================================
function [frame, coordsys] = cameraFrame(coordsys)
  % no principal axis turns about the camera axes
  frame = 'data';
  if strcmp(coordsys, 'none')
    frame = 'camera';
    coordsys = 'z';
  end
end
%=============================================================================
function ax = cameraAxes(fig)
  ax = fig.CurrentAxes;
  if isempty(ax) || ~isgraphics(ax, 'axes')
    ax = [];
  end
end
%=============================================================================
function resetCamera(fig)
  ax = cameraAxes(fig);
  if isempty(ax)
    return
  end
  if all(ax.View == [0 90])
    view(ax, 2);
  else
    view(ax, 3);
  end
  set(ax, 'CameraPositionMode', 'auto', 'CameraTargetMode', 'auto', ...
    'CameraUpVectorMode', 'auto', 'CameraViewAngleMode', 'auto');
end
%=============================================================================
function h = sceneLight(fig)
  h = findobj(fig, 'Type', 'light', 'Tag', 'CameraToolBarScenelight');
end
%=============================================================================
function resetSceneLight(fig)
  h = sceneLight(fig);
  if ~isempty(h)
    camlight(h(1), 'headlight');
  end
end
%=============================================================================
function toggleSceneLight(fig, ax)
  h = sceneLight(fig);
  if ~isempty(h)
    h(1).Visible = onOff(~strcmp(char(h(1).Visible), 'on'));
  elseif ~isempty(ax)
    h = camlight(ax, 'headlight');
    h.Tag = 'CameraToolBarScenelight';
  end
end
%=============================================================================
function orbitSceneLight(fig, ax, az, el)
  h = sceneLight(fig);
  if isempty(h)
    h = camlight(ax, 'headlight');
    h.Tag = 'CameraToolBarScenelight';
  end
  [lightAz, lightEl] = lightAnglesFromCamera(ax, h(1));
  camlight(h(1), lightAz + az, max(min(lightEl + el, 90), -90));
end
%=============================================================================
function [az, el] = lightAnglesFromCamera(ax, h)
  % angles of the light about the camera target, measured from the camera
  target = ax.CameraTarget;
  forward = ax.CameraPosition - target;
  up = ax.CameraUpVector;
  right = cross(up, forward);
  up = cross(forward, right);
  forward = forward / norm(forward);
  right = right / norm(right);
  up = up / norm(up);
  direction = h.Position;
  if strcmp(h.Style, 'local')
    direction = direction - target;
  end
  direction = direction / max(norm(direction), eps);
  az = atan2d(dot(direction, right), dot(direction, forward));
  el = asind(max(min(dot(direction, up), 1), -1));
end
%=============================================================================
function value = onOff(tf)
  if tf
    value = 'on';
  else
    value = 'off';
  end
end
%=============================================================================
