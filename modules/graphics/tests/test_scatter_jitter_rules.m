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
% Jitter rules: offsets reach half the jitter width, a point at a unique value
% moves with 'rand' but not with 'density', and the density scaling is relative
% to the densest point of all the groups.
%=============================================================================
yy = [-1.2 0.3 0.8 -0.4 1.9 0.1 -0.7 0.5 1.1 -1.6 0.2 0.9 -0.3 1.4 -0.9 0.6 -0.1 0.4 1.7 -0.5]';
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f);
%=============================================================================
% unique values: 'rand' moves the points, the largest offset is half the width
h = scatter(ax, 1:3, 1:3);
xlim(ax, [0 4]);
ylim(ax, [0 4]);
x0 = markerX(f);
unit = x0(2) - x0(1);
h.XJitter = 'rand';
offsets = (markerX(f) - x0) / unit;
assert_istrue(any(abs(offsets) > 1e-3));
assert_isapprox(max(abs(offsets)), 0.45, 1e-3);
h.XJitterWidth = 0.2;
offsets = (markerX(f) - x0) / unit;
assert_isapprox(max(abs(offsets)), 0.1, 1e-3);
h.XJitterDirection = 'positive';
offsets = (markerX(f) - x0) / unit;
assert_istrue(all(offsets >= -1e-3));
h.XJitterDirection = 'negative';
offsets = (markerX(f) - x0) / unit;
assert_istrue(all(offsets <= 1e-3));
% unique values: 'density' keeps the points in place
h.XJitterDirection = 'both';
h.XJitter = 'density';
offsets = (markerX(f) - x0) / unit;
assert_isapprox(offsets, zeros(1, 3), 1e-3);
delete(h);
%=============================================================================
% density scaling: the second group is twice as dense, the first one spreads half
h = scatter(ax, [ones(20, 1); 2 * ones(20, 1)], [yy; yy * 0.5 + 1]);
xlim(ax, [0 3]);
ylim(ax, [-3 3]);
x0 = markerX(f);
h.XJitter = 'rand';
xr = markerX(f);
h.XJitter = 'density';
xd = markerX(f);
moved = abs(xr - x0) > 1e-3;
ratios = NaN(1, 40);
ratios(moved) = (xd(moved) - x0(moved)) ./ (xr(moved) - x0(moved));
first = ratios(1:20);
second = ratios(21:40);
assert_isapprox(max(first), 0.5, 1e-3);
assert_isapprox(max(second), 1, 1e-3);
assert_istrue(all(ratios(moved) >= 0));
both = ~isnan(first) & ~isnan(second);
assert_isapprox(second(both), 2 * first(both), 1e-3);
r = (xd(2) - x0(2)) / (xr(2) - x0(2));
assert_isapprox(r, 0.4996, 1e-3);
% swarmchart uses the same density jitter
delete(h);
h = swarmchart(ax, [ones(20, 1); 2 * ones(20, 1)], [yy; yy * 0.5 + 1]);
xlim(ax, [0 3]);
ylim(ax, [-3 3]);
assert_isapprox(markerX(f), xd, 1e-3);
delete(h);
%=============================================================================
% equal values in a group: the full offsets are kept
h = scatter(ax, ones(4, 1), [3 3 3 3]');
xlim(ax, [0 2]);
ylim(ax, [0 6]);
x0 = markerX(f);
h.XJitter = 'rand';
xr = markerX(f);
h.XJitter = 'density';
assert_isapprox(markerX(f), xr, 1e-3);
delete(h);
%=============================================================================
% a large group (density summed on a grid): the densest point keeps its full offset
y = sort(randn(3000, 1));
h = scatter(ax, ones(3000, 1), y);
xlim(ax, [0 2]);
ylim(ax, [-6 6]);
x0 = markerX(f);
h.XJitter = 'rand';
xr = markerX(f);
h.XJitter = 'density';
xd = markerX(f);
moved = abs(xr - x0) > 0.5;
ratios = (xd(moved) - x0(moved)) ./ (xr(moved) - x0(moved));
assert_istrue(all(ratios > -1e-3 & ratios < 1 + 1e-3));
assert_istrue(max(ratios) > 0.99);
delete(h);
%=============================================================================
% the automatic limits make room for half of the jitter width
h = scatter(ax, 1:5, 1:5);
axis(ax, 'auto');
h.XJitter = 'rand';
h.XJitterWidth = 3;
drawnow();
assert_isequal(ax.XLim, [-2 8]);
h.XJitterDirection = 'positive';
drawnow();
assert_isequal(ax.XLim, [1 7]);
h.XJitterDirection = 'negative';
drawnow();
assert_isequal(ax.XLim, [-1 5]);
delete(h);
h = bubblechart(ax, 1:3, 1:3, 1:3);
h.ZJitter = 'rand';
drawnow();
assert_isapprox(ax.ZLim, [-0.45 0.45], 1e-12);
delete(h);
%=============================================================================
% YJitter moves y only
h = scatter(ax, 1:3, ones(1, 3));
xlim(ax, [0 4]);
ylim(ax, [0 2]);
x0 = markerX(f);
y0 = markerY(f);
h.YJitter = 'rand';
assert_isapprox(markerX(f), x0, 1e-3);
assert_istrue(any(abs(markerY(f) - y0) > 1e-3));
delete(f);
%=============================================================================
function x = markerX(f)
  v = markerData(f);
  x = v(1, :);
end
%=============================================================================
function y = markerY(f)
  v = markerData(f);
  y = v(2, :);
end
%=============================================================================
function v = markerData(f)
  drawnow();
  d = nelson.graphics.internal.webDisplayList(f);
  tok = regexp(d, '"data":"([^"]*)","edgeWidth"', 'tokens', 'once');
  b = nelson.io.base64decode(tok{1});
  v = double(reshape(typecast(uint8(b), 'single'), 5, []));
end
%=============================================================================
