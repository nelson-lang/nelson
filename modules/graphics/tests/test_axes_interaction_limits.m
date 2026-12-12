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
% InteractionOptions of a 2-D axes: a pan or zoom changes the LimitsDimensions
% only; with PanLimitsBounded or ZoomLimitsBounded 'on', the view stays inside
% the Outer*Limits that are set ([0 0] leaves a dimension free); the restore
% view takes the Restored*Limits and RestoredView that are set.
%=============================================================================
function test_axes_interaction_limits()
  f = figure('Visible', 'off');
  ax = axes(f);
  plot(ax, 0:10, 0:10);
  ax.XLim = [0 10];
  ax.YLim = [0 10];
  %---------------------------------------------------------------------------
  % default: both dimensions move, zoom out is free
  act(f, ax, struct('action', 'zoom', 'factor', 0.5));
  assert_isapprox(ax.XLim, [-5 15], 1e-12);
  assert_isapprox(ax.YLim, [-5 15], 1e-12);
  %---------------------------------------------------------------------------
  % only x moves
  ax.XLim = [0 10];
  ax.YLim = [0 10];
  io = ax.InteractionOptions;
  io.LimitsDimensions = "x";
  ax.InteractionOptions = io;
  act(f, ax, struct('action', 'zoom', 'factor', 2));
  assert_isapprox(ax.XLim, [2.5 7.5], 1e-12);
  assert_isequal(ax.YLim, [0 10]);
  act(f, ax, struct('action', 'pan', 'dxFrac', -0.1, 'dyFrac', 0.1));
  assert_isapprox(ax.XLim, [3 8], 1e-12);
  assert_isequal(ax.YLim, [0 10]);
  %---------------------------------------------------------------------------
  % bounded zoom: a zoom out stops at the outer limits of x; y has none
  ax.XLim = [0 10];
  ax.YLim = [0 10];
  io.LimitsDimensions = "xy";
  io.OuterXLimits = [-2 12];
  ax.InteractionOptions = io;
  act(f, ax, struct('action', 'zoom', 'factor', 0.5));
  assert_isapprox(ax.XLim, [-2 12], 1e-12);
  assert_isapprox(ax.YLim, [-5 15], 1e-12);
  %---------------------------------------------------------------------------
  % pan is free until PanLimitsBounded is on
  ax.XLim = [0 10];
  act(f, ax, struct('action', 'pan', 'dxFrac', -0.5, 'dyFrac', 0));
  assert_isapprox(ax.XLim, [5 15], 1e-12);
  ax.XLim = [0 10];
  io.PanLimitsBounded = 'on';
  ax.InteractionOptions = io;
  act(f, ax, struct('action', 'pan', 'dxFrac', -0.5, 'dyFrac', 0));
  assert_isapprox(ax.XLim, [2 12], 1e-12);
  act(f, ax, struct('action', 'pan', 'dxFrac', 0.9, 'dyFrac', 0));
  assert_isapprox(ax.XLim, [-2 8], 1e-12);
  %---------------------------------------------------------------------------
  % the page learns the dimensions and the bounds
  frame = jsondecode(nelson.graphics.internal.webDisplayList(f));
  entry = axesEntry(frame, ax);
  assert_isequal(entry.navigation.dimensions, 'xy');
  assert_isequal(entry.navigation.panBounds(1:2), [-2; 12]);
  assert_isequal(entry.navigation.zoomBounds(1:2), [-2; 12]);
  %---------------------------------------------------------------------------
  % restore view: the restored limits given win
  io = ax.InteractionOptions;
  io.RestoredXLimits = [1 4];
  ax.InteractionOptions = io;
  act(f, ax, struct('action', 'restore'));
  assert_isequal(ax.XLim, [1 4]);
  %---------------------------------------------------------------------------
  % a free axes sends no navigation entry
  ax2 = axes(f, 'Position', [0.6 0.6 0.3 0.3]);
  plot(ax2, 1:3);
  frame = jsondecode(nelson.graphics.internal.webDisplayList(f));
  entry = axesEntry(frame, ax2);
  assert_isfalse(isfield(entry, 'navigation'));
  close(f);
end
%=============================================================================
function act(f, ax, request)
  request.axesHandle = nelson.graphics.internal.webGraphicsHandle(ax, 'number');
  nelson.graphics.internal.webFigureAction(nelson.graphics.internal.webGraphicsHandle(f, 'number'), ...
    jsonencode(request));
end
%=============================================================================
function entry = axesEntry(frame, ax)
  entry = [];
  axesList = frame.rotatableAxes;
  if ~iscell(axesList)
    axesList = num2cell(axesList);
  end
  for k = 1:numel(axesList)
    if axesList{k}.handle == nelson.graphics.internal.webGraphicsHandle(ax, 'number')
      entry = axesList{k};
    end
  end
end
%=============================================================================
