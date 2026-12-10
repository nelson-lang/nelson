%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function response = __web_figure_action__(handle, encoded, renderDisplayList)
  if nargin < 3
    renderDisplayList = true;
  end
  f = __web_graphics_handle__(handle, 'object');
  if ~isgraphics(f, 'figure')
    error('Nelson:graphics:expectedFigure', 'Figure object expected.');
  end
  request = jsondecode(encoded);
  action = request.action;
  inspectHandle = -1;
  if isfield(request, 'inspectHandle')
    inspectHandle = request.inspectHandle;
  end
  [handled, response] = web_figure_action_without_axes(f, handle, request);
  if handled
    return;
  end
  ax = get(f, 'CurrentAxes');
  if isfield(request, 'axesHandle') && request.axesHandle > 0
    ax = __web_graphics_handle__(request.axesHandle, 'object');
  end
  % A figure containing subplots may expose CurrentAxes as a handle array
  % while a pointer action is being dispatched.  All navigation helpers are
  % scalar-axis operations; passing that array into get/set or is2D raises
  % conversionNotSupported.  The client supplies axesHandle for pointer
  % gestures, but keep the fallback safe for wheel/restore actions arriving
  % during a subplot refresh as well.
  if ~isempty(ax) && numel(ax) > 1
    ax = ax(1);
  end
  web_figure_check_axes(f, ax, action, request);
  compactView = isfield(request, 'compactView') && request.compactView;
  % A compact frame is only valid when the axes decorations do not need to be
  % repainted.  Visible axes can otherwise enter a transient handle-array
  % state during drawnow/view updates, independently of the raster fallback
  % selected by the client.  Keep the compact path for hidden axes and use the
  % regular display list for visible axes in every frontend.
  if compactView && ~isempty(ax)
    if ~strcmp(char(get(ax, 'Visible')), 'off')
      compactView = false;
    end
  end
  [handled, response] = web_figure_query(f, handle, ax, request, inspectHandle);
  if handled
    return;
  end
  if isempty(ax) && ~any(strcmp(action, {'properties', 'undo', 'redo', 'insert', 'selectannotation'}))
    error('Nelson:graphics:expectedAxes', 'Axes graphic object expected.');
  end
  if any(strcmp(action, {'modestart', 'modeend', 'modemenu', 'modemotion'}))
    response = web_figure_mode_gesture(f, ax, request);
    return;
  end
  % the steps of a gesture whose press the ButtonDownFilter took are left aside
  if any(strcmp(action, {'view', 'zoom', 'pan'})) && modeGestureFiltered(f)
    response = '{}';
    return;
  end
  if any(strcmp(action, {'view', 'zoom', 'pan', 'fit'}))
    web_figure_reference_view(ax, 'capture');
  end
  record = any(strcmp(action, {'properties', 'view', 'zoom', 'pan', 'fit', 'restore', 'floor', ...
    'isolate', 'insert', 'brush'}));
  inserted = struct();
  if record
    before = __web_figure_history__(f, 'begin');
  end
  try
    switch action
      case {'undo', 'redo'}
        __web_figure_history__(f, action);
      case 'isolate'
        web_figure_isolate(f, ax, request);
      case 'select'
        set(f, 'CurrentAxes', ax);
      case {'restore', 'reference'}
        web_figure_reference_view(ax, action);
      case 'properties'
        web_figure_properties(f, ax, request);
      case 'view'
        if isfield(request, 'resetCamera') && request.resetCamera
          set(ax, 'CameraPositionMode', 'auto', 'CameraTargetMode', 'auto', ...
            'CameraUpVectorMode', 'auto', 'CameraViewAngleMode', 'auto');
        end
        if renderDisplayList
          % Absolute azimuth/elevation must orbit a manual camera about its
          % target at constant radius, like the interactive drag path. A bare
          % view() only updates View, which a manual camera ignores for its
          % position; routing through the shared setter keeps both in sync (and
          % is equivalent to view() for an automatic camera). The full figure
          % frame is rebuilt below; the compact frame here is discarded.
          __web_display_list__(f, ax, request.azimuth, request.elevation, true);
        else
          % The caller only needs the updated camera state here: the same
          % setter, called without an output, renders no frame. A bare view()
          % would give a camera placed by a pan back to the view.
          __web_display_list__(f, ax, request.azimuth, request.elevation, false);
        end
      case 'zoom'
        if is2D(ax)
          web_figure_navigate_2d(ax, request);
        elseif modeAllowsAxes(ax, 'zoom')
          webFigureZoom3d(ax, request);
        end
      case 'pan'
        if is2D(ax)
          web_figure_navigate_2d(ax, request);
        elseif modeAllowsAxes(ax, 'pan')
          web_figure_pan_3d(ax, request);
        end
      case 'fit'
        set(ax, 'XLimMode', 'auto', 'YLimMode', 'auto', 'ZLimMode', 'auto', ...
          'CameraViewAngleMode', 'auto', 'CameraPositionMode', 'auto', ...
          'CameraTargetMode', 'auto', 'CameraUpVectorMode', 'auto');
      case 'floor'
        web_figure_floor(ax, request.enabled);
      case 'pick'
        response = web_figure_pick(f, handle, request);
        return;
      case 'brush'
        inserted = web_figure_history_record('brush', f, @() web_figure_brush(f, ax, request));
      case 'insert'
        inserted = web_figure_insert(f, ax, request);
      case 'selectannotation'
        % a selection is not an undo step
        web_figure_insert(f, ax, struct('item', 'select', 'handle', request.handle));
      case {'movetip', 'deletetip', 'tiplocation', 'steptip'}
        response = web_figure_datatip_action(f, handle, request);
        return;
      case 'step'
        object = __web_graphics_handle__(request.objectHandle, 'object');
        if ~isgraphics(object) || ~isequal(ancestor(object, 'figure'), f)
          error('Nelson:graphics:invalidTarget', 'Object belongs to another figure.');
        end
        point = jsondecode(__web_figure_pick__(f, 0, 0, object, request.index));
        response = jsonencode(struct('state', __web_figure_state_full__(handle), 'point', point));
        return;
      otherwise
        error('Nelson:graphics:invalidAction', 'Unknown figure action.');
    end
  catch failure
    if record
      web_figure_restore_snapshot(f, before, __web_figure_history__(f, 'begin'));
    end
    rethrow(failure);
  end
  if ~renderDisplayList
    drawnow();
  end
  if record
    web_figure_commit(f, before, request, inserted);
  end
  metadata = jsonencode(struct('state', __web_figure_state_full__(handle, inspectHandle), ...
    'figureList', {__web_figure_list__()}));
  if isfield(inserted, 'edit')
    % the text an insertion opens for editing
    metadata = [metadata(1:end - 1), ',"edit":', jsonencode(inserted.edit), '}'];
  end
  if ~renderDisplayList
    response = metadata;
    % The compact flag is a rendering preference, not a reason to omit the
    % updated frame.  Visible axes are downgraded above to the regular display
    % list because compact mesh conversion is not safe while decorations are
    % being refreshed.  Always return that frame so zoom/pan/rotation can apply
    % the same update path as the WebView backend.
    if isfield(request, 'compactView') && ~isempty(ax)
      if compactView
        currentView = view(ax);
        displayList = __web_display_list__(f, ax, currentView(1), currentView(2), true);
      else
        displayList = __web_display_list__(f);
      end
      response = [metadata(1:end - 1), ',"displayList":', displayList, '}'];
    end
    return;
  end
  % Preserve the renderer's JSON arrays, including single-element draw lists.
  if strcmp(action, 'view') && isfield(request, 'compactView')
    if compactView
      displayList = __web_display_list__(f, ax, request.azimuth, request.elevation, true);
    else
      displayList = __web_display_list__(f);
    end
  else
    displayList = __web_display_list__(f);
  end
  response = [metadata(1:end - 1), ',"displayList":', displayList, '}'];
end
%=============================================================================
function [handled, response] = web_figure_action_without_axes(f, handle, request)
  % the actions of the figure itself, answered before any axes is looked for
  handled = true;
  response = '{}';
  switch request.action
    case 'export'
      response = jsonencode(web_figure_export(f, request));
    case 'frame'
      % The whole frame, every buffer included: what a page needs to draw a picture.
      response = ['{"displayList":', __web_display_list__(f), '}'];
    case 'hover'
      response = jsonencode(struct('hover', web_figure_hover(f, request)));
    case 'objectmenu'
      response = web_figure_object_menu(f, request);
    case 'editmenu'
      % the context menu of the plot edit mode for the object under (x, y)
      response = web_figure_edit_menu(f, struct('item', 'menu', 'x', request.x, ...
        'y', request.y));
      response = [response(1:end - 1), ',"displayList":', __web_display_list__(f), '}'];
    case 'mode'
      web_figure_mode(f, request.mode);
    case 'edit'
      % the plot edit mode: selection by click or box, deletion of the selection; a
      % move or a resize is an undo step, so is a chart dragged
      kind = '';
      if any(strcmp(request.item, {'place', 'nudge'}))
        kind = 'layout';
      elseif strcmp(request.item, 'box') && isfield(request, 'press') && ...
          ~(isfield(request, 'extend') && isequal(request.extend, true))
        kind = 'move';
      end
      if ~isempty(kind)
        before = __web_figure_history__(f, 'begin');
        changed = web_figure_history_record(kind, f, @() web_figure_edit(f, request));
        if isfield(changed, 'record')
          web_figure_commit(f, before, request, changed);
        end
      else
        % delete, cut and paste return the record of the objects they take away or add
        before = __web_figure_history__(f, 'begin');
        record = web_figure_edit(f, request);
        if ~isempty(record)
          web_figure_commit(f, before, request, struct('record', record));
        end
      end
      response = jsonencode(struct('state', __web_figure_state_full__(handle)));
      response = [response(1:end - 1), ',"displayList":', __web_display_list__(f), '}'];
    case 'deletealltips'
      % the menu of a data tip takes every tip of the figure away
      web_figure_tips_history(f, request, @() delete(findall(f, 'Type', 'datatip')));
      response = jsonencode(struct('state', __web_figure_state_full__(handle)));
      response = [response(1:end - 1), ',"displayList":', __web_display_list__(f), '}'];
    otherwise
      handled = false;
  end
end
%=============================================================================
function [handled, response] = web_figure_query(f, handle, ax, request, inspectHandle)
  % the questions the page asks, which change nothing
  handled = true;
  switch request.action
    case 'state'
      response = jsonencode(struct('state', __web_figure_state_full__(handle, inspectHandle), ...
        'figureList', {__web_figure_list__()}));
    case 'inspect'
      objectHandle = 0;
      if isfield(request, 'objectHandle')
        objectHandle = request.objectHandle;
      end
      response = jsonencode(__web_figure_inspect__(handle, objectHandle));
    case {'insertstate', 'textat'}
      response = web_figure_insert_query(f, ax, request.action, request);
    otherwise
      handled = false;
      response = '';
  end
end
%=============================================================================
function response = web_figure_pick(f, handle, request)
  % A figure or object that handles clicks itself gets no data point pick.
  if isempty(get(f, 'WindowButtonDownFcn'))
    point = jsondecode(__web_figure_pick__(f, request.x, request.y));
  else
    point = struct('found', false);
  end
  if isfield(point, 'found') && point.found && isfield(point, 'objectHandle')
    picked = __web_graphics_handle__(point.objectHandle, 'object');
    if isgraphics(picked) && ~isempty(get(picked, 'ButtonDownFcn'))
      point = struct('found', false);
    elseif isgraphics(picked) && web_figure_takes_data_tips(picked)
      % a click pins a data tip on the point, or takes away the one already there
      web_figure_tips_history(f, request, @() web_figure_pin_datatip(picked, point));
      point = struct('found', false, 'pinned', true);
    end
  end
  response = jsonencode(struct('state', __web_figure_state_full__(handle), 'point', point));
  if isfield(point, 'pinned')
    % the frame shows the data tip pinned or taken away
    response = [response(1:end - 1), ',"displayList":', __web_display_list__(f), '}'];
  end
end
%=============================================================================
function response = web_figure_datatip_action(f, handle, request)
  % a drag of the point of a data tip moves it to the nearest point of its chart, a
  % drag of its box puts the box at another corner; the Delete key takes the current
  % tip away, an arrow key moves it to the next or the previous point of its chart
  tip = __web_graphics_handle__(request.tip, 'object');
  if ~isgraphics(tip) || ~strcmp(get(tip, 'Type'), 'datatip') || ~isequal(ancestor(tip, 'figure'), f)
    error('Nelson:graphics:invalidTarget', 'Object is not a data tip of this figure.');
  end
  if strcmp(request.action, 'deletetip')
    web_figure_tips_history(f, request, @() delete(tip));
  elseif strcmp(request.action, 'tiplocation')
    web_figure_tips_history(f, request, @() set(tip, 'Location', request.location));
  elseif strcmp(request.action, 'steptip')
    index = double(get(tip, 'DataIndex')) + sign(request.step);
    if index >= 1
      point = jsondecode(__web_figure_pick__(f, 0, 0, get(tip, 'Parent'), index));
      if isfield(point, 'found') && point.found
        web_figure_tips_history(f, request, @() web_figure_place_datatip(tip, point));
      end
    end
  else
    point = jsondecode(__web_figure_pick__(f, request.x, request.y, get(tip, 'Parent')));
    if isfield(point, 'found') && point.found
      web_figure_tips_history(f, request, @() web_figure_place_datatip(tip, point));
    end
  end
  response = jsonencode(struct('state', __web_figure_state_full__(handle)));
  response = [response(1:end - 1), ',"displayList":', __web_display_list__(f), '}'];
end
%=============================================================================
function web_figure_tips_history(f, request, change)
  % a change of the data tips is an undo step; the moves of one drag make one
  before = __web_figure_history__(f, 'begin');
  changed = web_figure_history_record('tips', f, change);
  if isfield(changed, 'record')
    web_figure_commit(f, before, request, changed);
  end
end
%=============================================================================
function web_figure_commit(f, before, request, changed)
  % one undo step, merged with the steps of the same gesture (historyGroup), with
  % the record of what it changed outside the view snapshot
  group = '';
  if isfield(request, 'historyGroup')
    group = request.historyGroup;
  end
  if isfield(changed, 'record')
    __web_figure_history__(f, 'commit', before, group, changed.record);
  else
    __web_figure_history__(f, 'commit', before, group);
  end
end
%=============================================================================
function web_figure_place_datatip(tip, point)
  fraction = 0;
  if isfield(point, 'fraction')
    fraction = point.fraction;
  end
  if fraction > 0
    set(tip, 'SnapToDataVertex', 'off', 'DataIndex', point.index, 'InterpolationFactor', fraction);
  else
    set(tip, 'DataIndex', point.index, 'InterpolationFactor', 0);
  end
  __datatip__(tip);
  applyDataTipUpdateFcn(ancestor(tip, 'figure'), tip);
end
%=============================================================================
function hover = web_figure_hover(f, request)
  % a pointer resting on a point of a chart shows what a data tip there would read,
  % without pinning it; a figure or chart that handles clicks itself shows nothing
  hover = struct('found', false);
  if ~isempty(get(f, 'WindowButtonDownFcn'))
    return;
  end
  point = jsondecode(__web_figure_pick__(f, request.x, request.y));
  if ~isfield(point, 'found') || ~point.found || ~isfield(point, 'tipPoint')
    return;
  end
  target = __web_graphics_handle__(point.objectHandle, 'object');
  if ~isgraphics(target) || ~isempty(get(target, 'ButtonDownFcn')) || ~web_figure_takes_data_tips(target)
    return;
  end
  fontName = 'Helvetica';
  fontSize = 10;
  if isprop(target, 'DataTipTemplate')
    tipTemplate = get(target, 'DataTipTemplate');
    fontName = get(tipTemplate, 'FontName');
    fontSize = get(tipTemplate, 'FontSize');
  end
  hover = struct('found', true, 'objectHandle', point.objectHandle, 'axesHandle', point.axesHandle, ...
    'index', point.index, 'point', point.tipPoint, 'rows', point.tipRows, ...
    'fontName', fontName, 'fontSize', fontSize);
end
%=============================================================================
function web_figure_check_axes(f, ax, action, request)
  % the axes a request names belongs to the figure; the insert gallery also
  % serves polar axes
  if ~isfield(request, 'axesHandle') || request.axesHandle <= 0
    return;
  end
  kinds = {'axes'};
  if any(strcmp(action, {'insert', 'insertstate'}))
    kinds = {'axes', 'polaraxes'};
  end
  if ~any(cellfun(@(kind) isgraphics(ax, kind), kinds)) || ~isequal(ancestor(ax, 'figure'), f)
    error('Nelson:graphics:invalidAxes', 'Axes belongs to another figure.');
  end
end
%=============================================================================
function response = web_figure_insert_query(f, ax, action, request)
  % insertstate: what the insert gallery shows for the selected axes; textat: the
  % text under a figure point, to edit in place
  if strcmp(action, 'insertstate')
    response = jsonencode(struct('insert', web_figure_insert(f, ax, struct('item', 'state'))));
  else
    response = jsonencode(web_figure_insert(f, ax, struct('item', 'textat', ...
      'x', request.x, 'y', request.y)));
  end
end
%=============================================================================
function tf = web_figure_takes_data_tips(target)
  % an image takes data tips with fixed rows, without a template
  tf = isprop(target, 'DataTipTemplate') || strcmp(get(target, 'Type'), 'image');
end
%=============================================================================
function web_figure_pin_datatip(target, point)
  fraction = 0;
  if isfield(point, 'fraction')
    fraction = point.fraction;
  end
  tips = findobj(target, 'Type', 'datatip');
  for k = 1:numel(tips)
    tip = tips(k);
    tipFraction = 0;
    if strcmp(char(tip.SnapToDataVertex), 'off')
      tipFraction = tip.InterpolationFactor;
    end
    if tip.DataIndex == point.index && abs(tipFraction - fraction) < 1e-9
      delete(tip);
      return;
    end
  end
  if fraction > 0
    tip = datatip(target, 'DataIndex', point.index, 'SnapToDataVertex', 'off', ...
      'InterpolationFactor', fraction);
  else
    tip = datatip(target, 'DataIndex', point.index);
  end
  % a tip placed in the data cursor mode belongs to the mode
  modes = __interaction_mode__(ancestor(target, 'figure'));
  if strcmp(modes.Mode, 'datacursor')
    markModeDataTip(tip);
  end
end
%=============================================================================
