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
% Every series drawn in an axes takes NextSeriesIndex, whatever its type and even
% with a color given; text, patch, rectangle, constant lines and animated lines take
% none. A SeriesIndex given by the caller leaves the cycle where it is. Setting
% ColorOrderIndex or LineStyleOrderIndex makes NextSeriesIndex 0 until cla.
% Expected values come from the reference.
%=============================================================================
f = figure('Visible', 'off');
ax = axes(f);
assert_isequal(ax.NextSeriesIndex, 1);
plot(ax, 1:3);
assert_isequal(ax.NextSeriesIndex, 2);
% a new plot without hold starts the cycle again
plot(ax, 1:3);
assert_isequal(ax.NextSeriesIndex, 2);
hold(ax, 'on');
l2 = plot(ax, 1:3);
assert_isequal(l2.SeriesIndex, 2);
l3 = plot(ax, 1:3, 'r');
assert_isequal(l3.SeriesIndex, 3);
assert_isequal(ax.NextSeriesIndex, 4);
% deleting a series gives no index back
delete(l3);
assert_isequal(ax.NextSeriesIndex, 4);
l4 = plot(ax, 1:3);
assert_isequal(l4.SeriesIndex, 4);
l4.SeriesIndex = 20;
assert_isequal(ax.NextSeriesIndex, 5);
%=============================================================================
% the cycle indices set by the user: SeriesIndex 0, colors from ColorOrderIndex
ax.ColorOrderIndex = 3;
assert_isequal(ax.NextSeriesIndex, 0);
l5 = plot(ax, 1:3);
assert_isequal(l5.SeriesIndex, 0);
assert_isapprox(l5.Color, ax.ColorOrder(3, :), 1e-12);
assert_isequal(ax.ColorOrderIndex, 4);
s = scatter(ax, 1:3, 1:3);
assert_isequal(s.SeriesIndex, 0);
cla(ax);
assert_isequal(ax.NextSeriesIndex, 1);
ax.LineStyleOrderIndex = 2;
assert_isequal(ax.NextSeriesIndex, 0);
cla(ax);
%=============================================================================
% one index per series, all types together
hold(ax, 'on');
h = {plot(ax, 1:3), scatter(ax, 1:3, 1:3), bar(ax, 1:3), area(ax, 1:3), stem(ax, 1:3), ...
  stairs(ax, 1:3), histogram(ax, randn(10, 1)), errorbar(ax, 1:3, 1:3, [1 1 1]), ...
  quiver(ax, 1:3, 1:3, 1:3, 1:3), line(ax, 1:3, 1:3), bubblechart(ax, 1:3, 1:3, 1:3), ...
  fplot(ax, @sin)};
for k = 1:numel(h)
  assert_isequal(h{k}.SeriesIndex, k);
end
p = plot(ax, [1:3; 2:4]');
assert_isequal([p.SeriesIndex], [13 14]);
assert_isequal(ax.NextSeriesIndex, 15);
% decorations take no index
t = text(ax, 1, 1, 'a');
assert_isequal(t.SeriesIndex, 'none');
pa = patch(ax, [0 1 1], [0 0 1], 'r');
assert_isequal(pa.SeriesIndex, 'none');
xl = xline(ax, 1);
assert_isequal(xl.SeriesIndex, 'none');
surf(ax, peaks(5));
assert_isequal(ax.NextSeriesIndex, 15);
b = bar(ax, [1 2; 3 4]);
assert_isequal([b.SeriesIndex], [15 16]);
%=============================================================================
% a SeriesIndex given by the caller takes nothing from the cycle
cla(ax);
l = plot(ax, 1:3, 'SeriesIndex', 5);
assert_isequal(l.SeriesIndex, 5);
assert_isequal(ax.NextSeriesIndex, 1);
l = plot(ax, 1:3);
assert_isequal(l.SeriesIndex, 1);
s = scatter(ax, 1:3, 1:3, 'SeriesIndex', 9);
assert_isequal(s.SeriesIndex, 9);
assert_isequal(ax.NextSeriesIndex, 2);
ax.ColorOrder = lines(3);
assert_isequal(ax.NextSeriesIndex, 2);
%=============================================================================
f2 = figure('Visible', 'off');
pax = polaraxes(f2);
hold(pax, 'on');
pp = polarplot(pax, 1:3);
ps = polarscatter(pax, 1:3, 1:3);
ph = polarhistogram(pax, rand(9, 1));
assert_isequal([pp.SeriesIndex, ps.SeriesIndex, ph.SeriesIndex], [1 2 3]);
assert_isequal(pax.NextSeriesIndex, 4);
close([f, f2]);
%=============================================================================
% savefig/openfig: the reopened axes go on counting, and a cycle set by the user
% stays set
f = figure('Visible', 'off');
ax = axes(f);
hold(ax, 'on');
plot(ax, 1:3);
plot(ax, 2:4);
figfile = [tempdir(), 'test_next_series_index.fig'];
savefig(f, figfile);
g = openfig(figfile, 'invisible');
ax2 = findobj(g, 'Type', 'axes');
assert_isequal(ax2.NextSeriesIndex, 3);
assert_isequal(ax2.ColorOrderIndex, 3);
hold(ax2, 'on');
l = plot(ax2, 3:5);
assert_isequal(l.SeriesIndex, 3);
close(g);
ax.ColorOrderIndex = 1;
assert_isequal(ax.NextSeriesIndex, 0);
savefig(f, figfile);
g = openfig(figfile, 'invisible');
ax2 = findobj(g, 'Type', 'axes');
assert_isequal(ax2.NextSeriesIndex, 0);
close([f, g]);
rmfile(figfile);
%=============================================================================
