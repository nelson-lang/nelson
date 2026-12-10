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
% Pinning, moving and deleting data tips and brushing from the figure window
% are undo steps: undo puts the tips or the brushed data back, redo again.
%=============================================================================
function test_web_figure_history_tips_brush()
  checkTips();
  checkTipDrag();
  checkBrush();
end
%=============================================================================
function checkTips()
  [f, h] = tipFigure();
  handle = __web_graphics_handle__(f, 'number');
  pick = jsonencode(struct('action', 'pick', 'x', 200, 'y', 140));
  __web_figure_action__(handle, pick);
  assert_isequal(numel(h.Children), 1);
  act(handle, struct('action', 'undo'));
  assert_isequal(numel(h.Children), 0);
  act(handle, struct('action', 'redo'));
  assert_isequal(numel(h.Children), 1);
  assert_isequal(h.Children(1).DataIndex, 2);
  % delete one, then every tip
  tip = h.Children(1);
  act(handle, struct('action', 'deletetip', 'tip', __web_graphics_handle__(tip, 'number')));
  assert_isequal(numel(h.Children), 0);
  act(handle, struct('action', 'undo'));
  assert_isequal(numel(h.Children), 1);
  datatip(h, 'DataIndex', 3);
  act(handle, struct('action', 'deletealltips'));
  assert_isequal(numel(h.Children), 0);
  act(handle, struct('action', 'undo'));
  assert_isequal(sort([h.Children.DataIndex]), [2 3]);
  % a click that pins nothing is no undo step
  status = __web_figure_history__(f, 'status');
  __web_figure_action__(handle, jsonencode(struct('action', 'pick', 'x', 5, 'y', 5)));
  assert_isequal(__web_figure_history__(f, 'status'), status);
  close(f);
end
%=============================================================================
function checkTipDrag()
  % the moves of one drag make one undo step
  [f, h] = tipFigure();
  handle = __web_graphics_handle__(f, 'number');
  tip = datatip(h, 'DataIndex', 1);
  number = __web_graphics_handle__(tip, 'number');
  move = struct('action', 'movetip', 'tip', number, 'x', 200, 'y', 140, 'historyGroup', 'drag-1');
  act(handle, move);
  move.x = 360;
  move.y = 240;
  act(handle, move);
  assert_isequal(h.Children(1).DataIndex, 3);
  act(handle, struct('action', 'undo'));
  assert_isequal(numel(h.Children), 1);
  assert_isequal(h.Children(1).DataIndex, 1);
  act(handle, struct('action', 'redo'));
  assert_isequal(h.Children(1).DataIndex, 3);
  close(f);
end
%=============================================================================
function checkBrush()
  f = figure('Visible', 'off', 'Position', [100 100 400 300]);
  ax = axes(f, 'Position', [0.1 40 / 300 0.8 200 / 300], 'XLim', [0 10], 'YLim', [0 100]);
  h = line(ax, 1:10, (1:10) .^ 2);
  drawnow();
  handle = __web_graphics_handle__(f, 'number');
  axesHandle = __web_graphics_handle__(ax, 'number');
  act(handle, struct('action', 'brush', 'axesHandle', axesHandle, 'mode', 'region', ...
    'regionXFrac', [0.25 0.45], 'regionYFrac', [0.75 1]));
  brushed = uint8([0 0 1 1 0 0 0 0 0 0]);
  assert_isequal(h.BrushData, brushed);
  act(handle, struct('action', 'undo'));
  assert_isequal(nnz(h.BrushData), 0);
  act(handle, struct('action', 'redo'));
  assert_isequal(h.BrushData, brushed);
  % removing the brushed points comes back with undo
  act(handle, struct('action', 'brush', 'mode', 'remove'));
  assert_isequal(h.XData, [1 2 5 6 7 8 9 10]);
  act(handle, struct('action', 'undo'));
  assert_isequal(h.XData, 1:10);
  assert_isequal(h.YData, (1:10) .^ 2);
  assert_isequal(h.BrushData, brushed);
  % clearing marks that were none is no undo step
  act(handle, struct('action', 'brush', 'mode', 'clear'));
  status = __web_figure_history__(f, 'status');
  act(handle, struct('action', 'brush', 'mode', 'clear'));
  assert_isequal(__web_figure_history__(f, 'status'), status);
  close(f);
end
%=============================================================================
function [f, h] = tipFigure()
  f = figure('Visible', 'off', 'Position', [100 100 400 300]);
  ax = axes('Parent', f, 'Position', [0.1 40 / 300 0.8 200 / 300]);
  set(ax, 'XLim', [0 10], 'YLim', [0 100]);
  h = line('Parent', ax, 'XData', [0 5 10], 'YData', [0 50 100]);
  drawnow();
  __web_display_list__(f);
end
%=============================================================================
function act(handle, request)
  __web_figure_action__(handle, jsonencode(request));
end
%=============================================================================
