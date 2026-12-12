%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% fimplicit draws its markers along each piece of curve no closer than 1.6 marker
% sizes (from the first vertex, the next vertex at least that far from the last
% marker; the last vertex ends the piece), takes the marker properties of a line,
% and rounds its tight limits as the other function plots do. Every expected value
% below was measured.
%=============================================================================
cases = {@(x,y) x.^2 + y.^2 - 4, 151, 6, 87; ...
  @(x,y) x.^2 + y.^2 - 4, 51, 6, 76; ...
  @(x,y) x.^2 + y.^2 - 4, 151, 12, 46; ...
  @(x,y) y - sin(x), 151, 6, 83};
for k = 1:size(cases, 1)
  [fn, density, markerSize, expected] = cases{k, :};
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  h = fimplicit(fn, 'Marker', 'o', 'MeshDensity', density, 'MarkerSize', markerSize);
  drawnow();
  asserts.isequal(markerCount(f), expected);
  close(f);
end
%=============================================================================
f = figure('Visible', 'off');
h = fimplicit(@(x,y) x.^2 + y.^2 - 4, 'Marker', 's', 'MarkerSize', 10, ...
  'MarkerEdgeColor', 'r', 'MarkerFaceColor', 'g', 'SeriesIndex', 3, 'MarkerMode', 'manual');
asserts.isequal(h.MarkerSize, 10);
asserts.isequal(h.MarkerEdgeColor, [1 0 0]);
asserts.isequal(h.MarkerFaceColor, [0 1 0]);
asserts.isequal(h.SeriesIndex, 3);
asserts.isequal(h.MarkerMode, 'manual');
close(f);
%=============================================================================
cases = {@(x,y) y - sin(x), [-5 5], [-1 1]; ...
  @(x,y) x.^2 + y.^2 - 0.09, [-0.3 0.3], [-0.3 0.3]; ...
  @(x,y) x.^2 + y.^2 - 0.01, [-0.0944444 0.0944444], [-0.0944444 0.0944444]; ...
  @(x,y) x.^2 - y.^2 - 1, [-5 5], [-4.89887 4.89887]};
for k = 1:size(cases, 1)
  [fn, xl, yl] = cases{k, :};
  f = figure('Visible', 'off');
  fimplicit(fn);
  ax = gca;
  drawnow();
  asserts.isapprox(ax.XLim, xl, 0, 1e-5);
  asserts.isapprox(ax.YLim, yl, 0, 1e-5);
  close(f);
end
%=============================================================================
function n = markerCount(f)
  bytes = nelson.graphics.internal.webFigureFrame(f, true);
  headerLength = double(typecast(bytes(5:8), 'uint32'));
  frame = jsondecode(char(bytes(9:8 + headerLength)));
  n = 0;
  for k = 1:numel(frame.primitives)
    if strcmp(frame.primitives{k}.kind, 'points')
      n = n + frame.primitives{k}.count;
    end
  end
end
%=============================================================================
