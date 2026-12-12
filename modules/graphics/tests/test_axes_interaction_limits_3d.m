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
% InteractionOptions.LimitsDimensions of a 3-D axes: a pan or zoom changes the
% limits of the dimensions listed only; with all three, a zoom narrows the limits
% about their centre and keeps the box and the view angle. RotateIndicator 'azimuthelevation' asks the page to
% show the view while rotating.
%=============================================================================
function test_axes_interaction_limits_3d()
  f = figure('Visible', 'off');
  ax = axes(f);
  [X, Y] = meshgrid(-2:0.5:2);
  surf(ax, X, Y, X .* exp(-X.^2 - Y.^2));
  view(ax, 3);
  set(ax, 'XLim', [-2 2], 'YLim', [-2 2], 'ZLim', [-1 1]);
  drawnow();
  %---------------------------------------------------------------------------
  % free: the zoom narrows the limits about their centre, the view angle stays automatic
  act(f, ax, struct('action', 'zoom', 'factor', 2));
  assert_isapprox(ax.XLim, [-1 1], 1e-12);
  assert_isapprox(ax.YLim, [-1 1], 1e-12);
  assert_isapprox(ax.ZLim, [-0.5 0.5], 1e-12);
  assert_isequal(ax.CameraViewAngleMode, 'auto');
  act(f, ax, struct('action', 'fit'));
  set(ax, 'XLim', [-2 2], 'YLim', [-2 2], 'ZLim', [-1 1]);
  %---------------------------------------------------------------------------
  % x only: zoom about the center of x, other limits and view angle kept
  io = ax.InteractionOptions;
  io.LimitsDimensions = "x";
  ax.InteractionOptions = io;
  angle = ax.CameraViewAngle;
  act(f, ax, struct('action', 'zoom', 'factor', 2));
  assert_isapprox(ax.XLim, [-1 1], 1e-12);
  assert_isequal(ax.YLim, [-2 2]);
  assert_isequal(ax.ZLim, [-1 1]);
  assert_isapprox(ax.CameraViewAngle, angle, 1e-12);
  act(f, ax, struct('action', 'pan', 'dxFrac', 0.1, 'dyFrac', -0.05));
  assert_isfalse(isequal(ax.XLim, [-1 1]));
  assert_isapprox(diff(ax.XLim), 2, 1e-12);
  assert_isequal(ax.YLim, [-2 2]);
  assert_isequal(ax.ZLim, [-1 1]);
  %---------------------------------------------------------------------------
  % x and y: z kept
  set(ax, 'XLim', [-2 2], 'YLim', [-2 2]);
  io.LimitsDimensions = "xy";
  ax.InteractionOptions = io;
  act(f, ax, struct('action', 'zoom', 'factor', 0.5));
  assert_isapprox(ax.XLim, [-4 4], 1e-12);
  assert_isapprox(ax.YLim, [-4 4], 1e-12);
  assert_isequal(ax.ZLim, [-1 1]);
  act(f, ax, struct('action', 'pan', 'dxFrac', 0.1, 'dyFrac', -0.05));
  assert_isequal(ax.ZLim, [-1 1]);
  %---------------------------------------------------------------------------
  % the page learns a dimension left out
  frame = jsondecode(nelson.graphics.internal.webDisplayList(f));
  entry = axesEntry(frame, ax);
  assert_isequal(entry.navigation.dimensions, 'xy');
  assert_isfalse(isfield(entry, 'rotateIndicator'));
  io.RotateIndicator = "azimuthelevation";
  ax.InteractionOptions = io;
  entry = axesEntry(jsondecode(nelson.graphics.internal.webDisplayList(f)), ax);
  assert_istrue(entry.rotateIndicator);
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
