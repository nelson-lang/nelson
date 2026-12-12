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
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
t = linspace(0, 2 * pi, 50);
r = 2 + sin(3 * t);
h = polar(t, r);
ax = gca();
asserts.isequal(h.Type, 'line');
asserts.isapprox(h.XData, r .* cos(t), 1e-12);
asserts.isapprox(h.YData, r .* sin(t), 1e-12);
asserts.isequal(h.Color, ax.ColorOrder(1, :));
asserts.istrue(strcmp(ax.Visible, 'off'));
asserts.isequal(ax.DataAspectRatio, [1 1 1]);
asserts.isapprox(ax.XLim, [-3 3], 1e-12);
asserts.isapprox(ax.YLim, [-3.45 3.45], 1e-12);
asserts.isequal(ax.NextPlot, 'replace');
asserts.isequal(numel(ax.Children), 1);
% the grid: a disc, three rings with their radius, six spokes, twelve angles
grid = allchild(ax);
asserts.isequal(numel(grid), 26);
asserts.isequal(grid(end).Type, 'patch');
asserts.isequal(grid(end).FaceColor, ax.Color);
asserts.isequal(grid(end).EdgeColor, ax.XColor);
asserts.isequal(grid(end).HandleVisibility, 'off');
texts = findall(ax, 'Type', 'text', 'HandleVisibility', 'off');
labels = arrayfun(@(o) o.String, texts, 'UniformOutput', false);
expected = {'0', '180', '330', '150', '300', '120', '270', '90', '240', '60', '210', '30', '  3', '  2', '  1'};
asserts.isequal(labels(:)', expected);
asserts.isapprox(texts(end).Position, [1.05 * cosd(82), 1.05 * sind(82), 0], 1e-12);
asserts.isequal(texts(end).HorizontalAlignment, 'left');
asserts.isequal(texts(end).VerticalAlignment, 'bottom');
asserts.isapprox(texts(12).Position, [3.3 * cosd(30), 3.3 * sind(30), 0], 1e-12);
asserts.isequal(texts(12).HorizontalAlignment, 'center');
rings = findall(ax, 'Type', 'line', 'HandleVisibility', 'off');
asserts.isequal(numel(rings), 9);
asserts.isapprox(rings(1).Color, [217 217 217] / 255, 1e-12);
asserts.isequal(rings(1).LineWidth, 1);
asserts.isequal(numel(rings(end).XData), 101);
asserts.isapprox(max(rings(end).XData), 1, 1e-12);
%=============================================================================
% the rings follow the ticks of the radius
radii = {3, 7, 123, 0.05, 1};
rings = {{'  3', '  2', '  1'}, {'  8', '  6', '  4', '  2'}, {'  150', '  100', '  50'}, ...
  {'  0.05', '  0.04', '  0.03', '  0.02', '  0.01'}, {'  1', '  0.8', '  0.6', '  0.4', '  0.2'}};
limits = [3.45, 9.2, 172.5, 0.0575, 1.15];
for k = 1:numel(radii)
  clf(f);
  polar(t, radii{k} + 0 * t);
  texts = findall(gca(), 'Type', 'text', 'HandleVisibility', 'off');
  labels = arrayfun(@(o) o.String, texts, 'UniformOutput', false);
  asserts.isequal(labels(13:end)', rings{k});
  asserts.isapprox(get(gca(), 'YLim'), limits(k) * [-1 1], 1e-12);
end
%=============================================================================
% line specification, negative radius, columns, one input, axes argument
clf(f);
h = polar(t, 10 * r, 'r--');
asserts.isequal(h.Color, [1 0 0]);
asserts.isequal(h.LineStyle, '--');
clf(f);
h = polar(t, -r);
asserts.isapprox(h.XData(1), -2, 1e-12);
asserts.isapprox(get(gca(), 'YLim'), [-3.45 3.45], 1e-12);
clf(f);
h = polar([t' t'], [r' 2 * r']);
asserts.isequal(numel(h), 2);
clf(f);
h = polar(r);
asserts.isapprox(h.XData(1:3), r(1:3) .* cos(1:3), 1e-12);
clf(f);
h = polar(gca(), t, r);
asserts.isequal(h.Type, 'line');
% held: the line only
clf(f);
plot(1:3);
hold on
polar(t, r);
asserts.isequal(numel(allchild(gca())), 2);
hold off
%=============================================================================
assert_checkerror('polar(1:3, 1:4)', 'Theta and rho must have the same size.', 'Nelson:polar:sizeMismatch');
assert_checkerror('polar(''a'')', 'Theta and rho must be numeric.', 'Nelson:polar:nonNumericInput');
close(f);
%=============================================================================
