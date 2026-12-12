%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% ButtonDownFilter, ActionPreCallback and ActionPostCallback of the zoom, pan and
% rotation modes around a gesture of the page ('modestart', steps, 'modeend').
%=============================================================================
function test_mode_gesture_callbacks()
  global MODE_TRACE
  MODE_TRACE = {};
  f = figure('Visible', 'off', 'Position', [100 100 400 300]);
  ax = axes(f, 'Units', 'pixels', 'Position', [51 51 300 200], 'XLim', [0 10], 'YLim', [0 10]);
  hold(ax, 'on');
  h = line(ax, [0 10], [5 5], 'LineWidth', 3, 'ButtonDownFcn', @(src, evt) trace('line press'));
  z = zoom(f);
  zoom(f, 'on');
  % no hooks: the page reports nothing
  assert_isfalse(isfield(modeOf(f), 'hooks'));
  z.ActionPreCallback = @(src, evt) trace(sprintf('pre %d %d', isgraphics(src, 'figure'), isequal(evt.Axes, ax)));
  z.ActionPostCallback = {@(src, evt, tag) trace(['post ' tag]), 'zoom'};
  assert_istrue(modeOf(f).hooks);
  %---------------------------------------------------------------------------
  % a gesture: pre at the start, post at the end
  answer = act(f, ax, struct('action', 'modestart', 'mode', 'zoom', 'xFrac', 0.5, 'yFrac', 0.2));
  assert_isfalse(answer.filtered);
  act(f, ax, struct('action', 'zoom', 'factor', 2));
  act(f, ax, struct('action', 'modeend', 'mode', 'zoom'));
  assert_isequal(MODE_TRACE, {'pre 1 1', 'post zoom'});
  assert_isapprox(ax.XLim, [2.5 7.5], 1e-12);
  %---------------------------------------------------------------------------
  % the filter takes a press on the line: its ButtonDownFcn runs, the mode does nothing
  MODE_TRACE = {};
  ax.XLim = [0 10];
  z.ButtonDownFilter = @(obj, evt) isgraphics(obj, 'line');
  % the line is at y = 5, the pixel row 151 of the figure: 1 - 151 / 300 from the top
  answer = act(f, ax, struct('action', 'modestart', 'mode', 'zoom', 'xFrac', 0.5, 'yFrac', 1 - 151 / 300));
  assert_istrue(answer.filtered);
  act(f, ax, struct('action', 'zoom', 'factor', 2));
  act(f, ax, struct('action', 'modeend', 'mode', 'zoom'));
  % the callbacks of the press run with the events of the figure
  drawnow();
  assert_isequal(MODE_TRACE, {'line press'});
  assert_isequal(ax.XLim, [0 10]);
  % a press beside the line stays with the mode
  MODE_TRACE = {};
  answer = act(f, ax, struct('action', 'modestart', 'mode', 'zoom', 'xFrac', 0.5, 'yFrac', 0.2));
  assert_isfalse(answer.filtered);
  act(f, ax, struct('action', 'modeend', 'mode', 'zoom'));
  assert_isequal(MODE_TRACE, {'pre 1 1', 'post zoom'});
  %---------------------------------------------------------------------------
  % hooks of another mode are not reported
  z.ButtonDownFilter = [];
  z.ActionPreCallback = [];
  z.ActionPostCallback = [];
  assert_isfalse(isfield(modeOf(f), 'hooks'));
  p = pan(f);
  p.ActionPostCallback = @(src, evt) trace('pan post');
  assert_isfalse(isfield(modeOf(f), 'hooks'));
  pan(f, 'on');
  assert_istrue(modeOf(f).hooks);
  MODE_TRACE = {};
  act(f, ax, struct('action', 'modestart', 'mode', 'pan', 'xFrac', 0.5, 'yFrac', 0.2));
  act(f, ax, struct('action', 'modeend', 'mode', 'pan'));
  assert_isequal(MODE_TRACE, {'pan post'});
  r = rotate3d(f);
  r.ActionPreCallback = @(src, evt) trace('rotate pre');
  rotate3d(f, 'on');
  assert_istrue(modeOf(f).hooks);
  MODE_TRACE = {};
  act(f, ax, struct('action', 'modestart', 'mode', 'rotate', 'xFrac', 0.5, 'yFrac', 0.2));
  act(f, ax, struct('action', 'modeend', 'mode', 'rotate'));
  assert_isequal(MODE_TRACE, {'rotate pre'});
  rotate3d(f, 'off');
  %---------------------------------------------------------------------------
  % brushing: the filter looks at the press point of the gesture
  b = brush(f);
  b.ButtonDownFilter = @(obj, evt) isgraphics(obj, 'line');
  b.ActionPreCallback = @(src, evt) trace('brush pre');
  brush(f, 'on');
  MODE_TRACE = {};
  act(f, ax, struct('action', 'brush', 'mode', 'point', 'x', 201, 'y', 151, 'extend', false, ...
    'pressX', 201, 'pressY', 151));
  drawnow();
  assert_isequal(MODE_TRACE, {'line press'});
  assert_istrue(isempty(h.BrushData));
  MODE_TRACE = {};
  act(f, ax, struct('action', 'brush', 'mode', 'point', 'x', 201, 'y', 151, 'extend', false, ...
    'pressX', 201, 'pressY', 201));
  assert_isequal(MODE_TRACE, {'brush pre'});
  brush(f, 'off');
  %---------------------------------------------------------------------------
  % right click in a mode: the menu of the mode, the inverse zoom or the ContextMenu
  z = zoom(f);
  zoom(f, 'on');
  answer = act(f, ax, struct('action', 'modemenu', 'mode', 'zoom'));
  assert_isequal(fieldnames(answer), cell(0, 1));
  z.RightClickAction = 'InverseZoom';
  answer = act(f, ax, struct('action', 'modemenu', 'mode', 'zoom'));
  assert_istrue(answer.inverse);
  z.RightClickAction = 'PostContextMenu';
  c = uicontextmenu(f);
  first = uimenu(c, 'Text', 'First', 'MenuSelectedFcn', @(src, evt) trace('first'));
  second = uimenu(c, 'Text', 'Second', 'Separator', 'on', 'Enable', 'off');
  uimenu(second, 'Text', 'Inner');
  z.ContextMenu = c;
  answer = act(f, ax, struct('action', 'modemenu', 'mode', 'zoom'));
  assert_isequal(answer.menuHandle, nelson.graphics.internal.webGraphicsHandle(c, 'number'));
  % entries with other fields decode as a cell
  items = answer.items;
  assert_istrue(iscell(items));
  assert_isequal(items{1}.handle, nelson.graphics.internal.webGraphicsHandle(first, 'number'));
  assert_isequal(items{1}.text, 'First');
  assert_istrue(items{1}.hasCallback);
  assert_istrue(items{2}.separator);
  assert_istrue(items{2}.disabled);
  assert_isequal(items{2}.children.text, 'Inner');
  % the motion chosen in the menu of the mode
  act(f, ax, struct('action', 'modemotion', 'mode', 'zoom', 'motion', 'vertical'));
  assert_isequal(z.Motion, 'vertical');
  act(f, ax, struct('action', 'modemotion', 'mode', 'pan', 'motion', 'horizontal'));
  assert_isequal(pan(f).Motion, 'horizontal');
  zoom(f, 'off');
  %---------------------------------------------------------------------------
  % hittest at a point
  assert_isequal(hittest(f, [201 151]), h);
  assert_isequal(hittest(f, [201 201]), ax);
  assert_isequal(hittest(f, [10 10]), f);
  assert_checkerror('hittest(f, [1 2 3])', 'Point must be a real vector [x y].', 'Nelson:hittest:invalidPoint');
  close(f);
  clear global MODE_TRACE
end
%=============================================================================
function trace(text)
  global MODE_TRACE
  MODE_TRACE{end + 1} = text;
end
%=============================================================================
function answer = act(f, ax, request)
  request.axesHandle = nelson.graphics.internal.webGraphicsHandle(ax, 'number');
  answer = jsondecode(nelson.graphics.internal.webFigureAction(nelson.graphics.internal.webGraphicsHandle(f, ...
    'number'), jsonencode(request)));
end
%=============================================================================
function mode = modeOf(f)
  frame = jsondecode(nelson.graphics.internal.webDisplayList(f));
  mode = frame.interactionMode;
end
%=============================================================================
