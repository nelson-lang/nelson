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
% The Position of a ruler label reads where its axes draws it, in the Units of the label;
% a Position given by the user is kept, and no longer counts in the TightInset.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420], 'Color', [1 1 1]);
ax = axes('Parent', f);
plot(ax, 0:10, (0:10) * 3);
hx = xlabel(ax, 'HHHH');
hy = ylabel(ax, 'HHHH');
ht = title(ax, 'TT');
drawnow();
ax.Units = 'pixels';
box = ax.Position;
ax.Units = 'normalized';
% data units: the middle of the ruler, a few pixels outside the box
assert_isequal(hx.Units, 'data');
px = hx.Position;
assert_isapprox(px(1), 5, 1e-12);
assert_istrue(px(2) < 0 && px(2) > -3);
py = hy.Position;
assert_isapprox(py(2), 15, 1e-12);
assert_istrue(py(1) < 0 && py(1) > -1);
assert_isequal(get(hx, 'PositionMode'), 'auto');
assert_isequal(get(hy, 'PositionMode'), 'auto');
% the extent of the label lies around its position
ex = hx.Extent;
assert_istrue(ex(1) < 5 && ex(1) + ex(3) > 5);
assert_istrue(ex(2) + ex(4) <= px(2) + 1e-6);
ey = hy.Extent;
assert_istrue(ey(2) < 15 && ey(2) + ey(4) > 15);
assert_istrue(ey(1) + ey(3) <= py(1) + 1e-6);
% pixels and normalized units count from the plot box
hx.Units = 'pixels';
pixels = hx.Position;
assert_istrue(abs(pixels(1) - (box(3) / 2 + 1)) <= 1);
assert_istrue(pixels(2) < -15 && pixels(2) > -30);
assert_isequal(get(hx, 'PositionMode'), 'auto');
hx.Units = 'normalized';
normalized = hx.Position;
assert_isapprox(normalized(1), 0.5, 1e-3);
assert_isapprox(normalized(2), (pixels(2) - 1) / box(4), 1e-6);
hx.Units = 'data';
assert_isapprox(hx.Position, px, 1e-9);
% the label follows the limits
ax.XLim = [0 20];
drawnow();
moved = hx.Position;
assert_isapprox(moved(1), 10, 1e-12);
assert_isapprox(moved(2), px(2), 1e-9);
moved = hy.Position;
assert_isapprox(moved(1), 2 * py(1), 1e-9);
%=============================================================================
% a label moved from where it is stays there
ax.Units = 'pixels';
before = ax.TightInset;
p = hx.Position;
hx.Position(2) = p(2) - 3;
drawnow();
assert_isequal(get(hx, 'PositionMode'), 'manual');
assert_isapprox(hx.Position, [10 p(2) - 3 0], 1e-9);
after = ax.TightInset;
assert_istrue(after(2) < before(2) - 10);
assert_isapprox(after([1 3 4]), before([1 3 4]), 1e-9);
ax.XLim = [0 40];
drawnow();
assert_isapprox(hx.Position, [10 p(2) - 3 0], 1e-9);
% its Units convert its Position, like any text
hx.Units = 'normalized';
assert_isapprox(hx.Position(1), 0.25, 5e-3);
hx.Units = 'data';
assert_isapprox(hx.Position(1:2), [10 p(2) - 3], 1e-2);
% given back to the axes
set(hx, 'PositionMode', 'auto');
drawnow();
assert_isequal(get(hx, 'PositionMode'), 'auto');
assert_isapprox(hx.Position(1), 20, 1e-12);
assert_isapprox(ax.TightInset, before, 1e-9);
% the same for the orientation
hy.Rotation = 0;
assert_isequal(get(hy, 'RotationMode'), 'manual');
assert_isequal(hy.HorizontalAlignment, 'right');
set(hy, 'RotationMode', 'auto');
assert_isequal(hy.Rotation, 90);
assert_isequal(hy.HorizontalAlignment, 'center');
assert_isequal(hy.VerticalAlignment, 'bottom');
%=============================================================================
% the title converts its Position with its Units
ax.XLim = [0 10];
drawnow();
data = ht.Position;
assert_isapprox(data(1), 5, 1e-9);
assert_istrue(data(2) > 30);
ht.Units = 'pixels';
pixels = ht.Position;
assert_istrue(abs(pixels(1) - (box(3) / 2 + 1)) <= 1.5);
assert_istrue(pixels(2) > box(4) && pixels(2) < box(4) + 8);
ht.Units = 'normalized';
normalized = ht.Position;
assert_isapprox(normalized(1), 0.5, 5e-3);
assert_istrue(normalized(2) > 1 && normalized(2) < 1.03);
ht.Units = 'data';
assert_isapprox(ht.Position(1:2), data(1:2), 1e-2);
close(f);
%=============================================================================
