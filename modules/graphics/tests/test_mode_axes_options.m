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
% What the zoom, pan and rotation modes may do in each axes: setAllowAxesZoom,
% setAxesZoomMotion, setAxesZoomConstraint and their pan and rotation forms,
% read by the page and applied by the engine.
%=============================================================================
function test_mode_axes_options()
  f = figure('Visible', 'off');
  a1 = subplot(1, 2, 1);
  plot(a1, 0:10, 0:10);
  a2 = subplot(1, 2, 2);
  plot(a2, 0:10, 0:10);
  h = zoom(f);
  p = pan(f);
  r = rotate3d(f);
  %---------------------------------------------------------------------------
  % defaults: columns, one row per axes
  assert_isequal(isAllowAxesZoom(h, [a1 a2]), [true; true]);
  assert_isequal(isAllowAxesZoom(h, [a1; a2]), [true; true]);
  assert_isequal(getAxesZoomMotion(h, [a1 a2]), {'both'; 'both'});
  assert_isequal(getAxesZoomMotion(h, a2), {'both'});
  assert_isequal(getAxesZoomConstraint(h, [a1 a2]), {'unconstrained'; 'unconstrained'});
  assert_isequal(getAxes3DPanAndZoomStyle(h, [a1 a2]), {'limits'; 'limits'});
  assert_isequal(isAllowAxesPan(p, [a1 a2]), [true; true]);
  assert_isequal(getAxesPanMotion(p, [a1 a2]), {'both'; 'both'});
  assert_isequal(isAllowAxesRotate(r, [a1 a2]), [true; true]);
  %---------------------------------------------------------------------------
  setAllowAxesZoom(h, a1, false);
  assert_isequal(isAllowAxesZoom(h, [a1 a2]), [false; true]);
  setAllowAxesZoom(h, [a1 a2], 1);
  assert_isequal(isAllowAxesZoom(h, [a1 a2]), [true; true]);
  setAxesZoomMotion(h, a2, 'horizontal');
  assert_isequal(getAxesZoomMotion(h, [a1 a2]), {'both'; 'horizontal'});
  % the Motion of the mode does not change what the axes were given
  h.Motion = 'vertical';
  assert_isequal(getAxesZoomMotion(h, [a1 a2]), {'both'; 'horizontal'});
  h.Motion = 'both';
  % any other text gives a free motion
  setAxesZoomMotion(h, a2, 'diagonal');
  assert_isequal(getAxesZoomMotion(h, a2), {'both'});
  setAxesZoomConstraint(h, a1, 'x');
  assert_isequal(getAxesZoomConstraint(h, [a1 a2]), {'x'; 'unconstrained'});
  assert_isequal(getAxesZoomMotion(h, [a1 a2]), {'horizontal'; 'both'});
  setAxesZoomConstraint(h, a1, 'unconstrained');
  setAllowAxesPan(p, a1, false);
  assert_isequal(isAllowAxesPan(p, [a1 a2]), [false; true]);
  setAxesPanMotion(p, a1, 'vertical');
  assert_isequal(getAxesPanMotion(p, [a1 a2]), {'vertical'; 'both'});
  assert_isequal(getAxesPanConstraint(p, [a1 a2]), {'y'; 'unconstrained'});
  setAllowAxesRotate(r, a1, false);
  assert_isequal(isAllowAxesRotate(r, [a1 a2]), [false; true]);
  %---------------------------------------------------------------------------
  % errors
  assert_checkerror('setAllowAxesZoom(h, a2, ''yes'')', 'Value must be 0 or 1.', 'Nelson:graphics:invalidModeAllow');
  assert_checkerror('setAllowAxesZoom(h, [a1 a2], [true false])', 'Value must be 0 or 1.', ...
    'Nelson:graphics:invalidModeAllow');
  assert_checkerror('setAllowAxesZoom(h, a2, 2)', 'Value must be 0 or 1.', 'Nelson:graphics:invalidModeAllow');
  assert_checkerror('setAllowAxesZoom(h, 5, true)', 'Axes objects expected.', 'Nelson:graphics:invalidModeAxes');
  assert_checkerror('isAllowAxesZoom(h, f)', 'Axes objects expected.', 'Nelson:graphics:invalidModeAxes');
  msg = 'Motion must be ''horizontal'', ''vertical'' or ''both''.';
  assert_checkerror('setAxesZoomMotion(h, a2, 3)', msg, 'Nelson:graphics:invalidModeMotion');
  %---------------------------------------------------------------------------
  % zoom(factor) leaves an axes kept out of zoom as it is, mode on or off
  setAllowAxesZoom(h, a1, false);
  a1.XLim = [0 10];
  a1.YLim = [0 10];
  axes(a1);
  zoom(2);
  assert_isequal(a1.XLim, [0 10]);
  setAllowAxesZoom(h, a1, true);
  zoom(2);
  assert_isapprox(a1.XLim, [2.5 7.5], 1e-12);
  %---------------------------------------------------------------------------
  % in zoom mode: the page is told, and the engine keeps the limits
  a1.XLim = [0 10];
  a1.YLim = [0 10];
  setAllowAxesZoom(h, a1, false);
  zoom(f, 'on');
  entry = axesEntry(f, a1);
  assert_isfalse(entry.modeAllowed);
  assert_isfalse(isfield(axesEntry(f, a2), 'modeAllowed'));
  act(f, a1, struct('action', 'zoom', 'factor', 2));
  assert_isequal(a1.XLim, [0 10]);
  % a pan of the same axes still moves outside the pan mode
  act(f, a1, struct('action', 'pan', 'dxFrac', 0.1, 'dyFrac', 0));
  assert_isapprox(a1.XLim, [-1 9], 1e-12);
  %---------------------------------------------------------------------------
  % the motion of an axes narrows its zoom, over the Motion of the mode
  a2.XLim = [0 10];
  a2.YLim = [0 10];
  h.Motion = 'vertical';
  setAxesZoomMotion(h, a2, 'horizontal');
  assert_isequal(axesEntry(f, a2).navigation.dimensions, 'x');
  act(f, a2, struct('action', 'zoom', 'regionXFrac', [0.2 0.6], 'regionYFrac', [0.2 0.6]));
  assert_isapprox(a2.XLim, [2 6], 1e-12);
  assert_isequal(a2.YLim, [0 10]);
  % an axes given 'both' keeps it; one never given a motion follows the Motion
  % of the mode
  assert_isfalse(isfield(axesEntry(f, a1), 'navigation'));
  a3 = axes(f, 'Position', [0.4 0.8 0.1 0.1]);
  plot(a3, 1:3);
  assert_isequal(axesEntry(f, a3).navigation.dimensions, 'y');
  delete(a3);
  zoom(f, 'off');
  assert_isfalse(isfield(axesEntry(f, a1), 'modeAllowed'));
  assert_isfalse(isfield(axesEntry(f, a2), 'navigation'));
  %---------------------------------------------------------------------------
  % pan and rotation modes
  pan(f, 'on');
  assert_isfalse(axesEntry(f, a1).modeAllowed);
  assert_isequal(axesEntry(f, a1).navigation.dimensions, 'y');
  rotate3d(f, 'on');
  assert_isfalse(axesEntry(f, a1).modeAllowed);
  assert_isfalse(isfield(axesEntry(f, a2), 'modeAllowed'));
  rotate3d(f, 'off');
  close(f);
end
%=============================================================================
function act(f, ax, request)
  request.axesHandle = nelson.graphics.internal.webGraphicsHandle(ax, 'number');
  nelson.graphics.internal.webFigureAction(nelson.graphics.internal.webGraphicsHandle(f, 'number'), ...
    jsonencode(request));
end
%=============================================================================
function entry = axesEntry(f, ax)
  frame = jsondecode(nelson.graphics.internal.webDisplayList(f));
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
