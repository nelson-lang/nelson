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
% InteractionOptions.DatatipsPlacementMethod: 'vertex' puts the tip of a line on
% its nearest vertex; 'interpolate' on the nearest point of its segments, with
% interpolated values (in decades along a logarithmic axis); the index is the
% start of the segment. A line of a polar axes is picked where it is drawn and
% reported as Theta (in the ThetaAxisUnits) and R; interpolated on its drawn
% chord, R goes linearly and Theta by w = t*r2/((1 - t)*r1 + t*r2).
%=============================================================================
function test_axes_datatips_placement()
  f = figure('Visible', 'off', 'Position', [100 100 400 300]);
  % axes box: x from 40 to 360 px, y from 40 to 240 px; pick pixels count from the
  % bottom-left corner of the figure
  ax = axes('Parent', f, 'Position', [0.1 40 / 300 0.8 200 / 300]);
  set(ax, 'XLim', [0 10], 'YLim', [0 100]);
  % a line of plot: it has a data tip template
  h = plot(ax, [0 10], [0 100]);
  set(ax, 'XLim', [0 10], 'YLim', [0 100]);
  drawnow();
  nelson.graphics.internal.webDisplayList(f);
  % the pointer on the line at x = 3: the vertex method takes the first vertex
  point = jsondecode(nelson.graphics.internal.webFigurePick(f, 136, 100));
  assert_isequal(point.index, 1);
  assert_isequal(point.position(:)', [0 0 0]);
  %---------------------------------------------------------------------------
  io = ax.InteractionOptions;
  io.DatatipsPlacementMethod = "interpolate";
  ax.InteractionOptions = io;
  point = jsondecode(nelson.graphics.internal.webFigurePick(f, 136, 100));
  assert_isequal(point.index, 1);
  assert_isapprox(point.position(:)', [3 30 0], 1e-9);
  assert_isapprox(point.pixel(:)', [136 100], 1e-9);
  % off the line: the nearest point of the segment
  point = jsondecode(nelson.graphics.internal.webFigurePick(f, 200, 143));
  % segment from (40, 40) to (360, 240) px, pointer at (200, 143)
  t = ((200 - 40) * 320 + (143 - 40) * 200) / (320^2 + 200^2);
  assert_isapprox(point.position(:)', [10 * t, 100 * t, 0], 1e-9);
  assert_istrue(t > 0.5);
  assert_isequal(point.index, 1);
  % data tip rows show the interpolated values
  h.DataTipTemplate.DataTipRows(end + 1) = dataTipTextRow('X2', 'XData', '%.1f');
  point = jsondecode(nelson.graphics.internal.webFigurePick(f, 136, 100));
  assert_isequal(point.rows(end).value, '3.0');
  %---------------------------------------------------------------------------
  % logarithmic x: interpolated in decades
  set(ax, 'XScale', 'log', 'XLim', [1 100]);
  set(h, 'XData', [1 100]);
  drawnow();
  nelson.graphics.internal.webDisplayList(f);
  point = jsondecode(nelson.graphics.internal.webFigurePick(f, 200, 140));
  assert_isapprox(point.position(1), 10, 1e-9);
  assert_isapprox(point.position(2), 50, 1e-9);
  %---------------------------------------------------------------------------
  % a scatter keeps its vertices
  delete(h);
  s = scatter(ax, [2 8], [20 80]);
  set(ax, 'XScale', 'linear', 'XLim', [0 10], 'YLim', [0 100]);
  drawnow();
  nelson.graphics.internal.webDisplayList(f);
  point = jsondecode(nelson.graphics.internal.webFigurePick(f, 106, 82));
  assert_isequal(point.objectHandle, nelson.graphics.internal.webGraphicsHandle(s, 'number'));
  assert_isequal(point.position(:)', [2 20 0]);
  close(f);
  %---------------------------------------------------------------------------
  f = figure('Visible', 'off', 'Position', [100 100 400 300]);
  pax = polaraxes(f);
  h = polarplot(pax, [0 pi/2], [1 2]);
  drawnow();
  nelson.graphics.internal.webDisplayList(f);
  % the top of the polar circle: theta 90 degrees, r 2
  top = jsondecode(nelson.graphics.internal.webFigurePick(f, 207, 278));
  assert_isequal(top.objectHandle, nelson.graphics.internal.webGraphicsHandle(h, 'number'));
  assert_isequal(top.index, 2);
  assert_isapprox(top.position(:)', [90 2], 1e-9);
  assert_isequal(top.labels, {'Theta'; 'R'});
  start = jsondecode(nelson.graphics.internal.webFigurePick(f, 0, 0, h, 1));
  assert_isapprox(start.position(:)', [0 1], 1e-9);
  % a vertex method keeps the vertex nearest to a point of the chord
  at = start.pixel(:)' + 0.4 * (top.pixel(:)' - start.pixel(:)');
  point = jsondecode(nelson.graphics.internal.webFigurePick(f, at(1), at(2)));
  assert_istrue(ismember(point.index, [1 2]));
  io = pax.InteractionOptions;
  io.DatatipsPlacementMethod = "interpolate";
  pax.InteractionOptions = io;
  point = jsondecode(nelson.graphics.internal.webFigurePick(f, at(1), at(2)));
  assert_isequal(point.index, 1);
  assert_isapprox(point.position(:)', [90 * 0.4 * 2 / (0.6 + 0.4 * 2), 1.4], 1e-6);
  assert_isapprox(point.pixel(:)', at, 1e-6);
  pax.ThetaAxisUnits = 'radians';
  point = jsondecode(nelson.graphics.internal.webFigurePick(f, 207, 278));
  assert_isapprox(point.position(:)', [pi / 2, 2], 1e-9);
  close(f);
end
%=============================================================================
