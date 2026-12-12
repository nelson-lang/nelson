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
% a curve without color or line style of its own takes those of the next series
% of the axes and keeps both modes 'auto'
f = figure('Visible', 'off');
ax = axes(f);
h1 = fplot(ax, @sin);
hold(ax, 'on');
h2 = fplot(ax, @cos);
h3 = fplot(ax, @(x) x, 'r--');
h4 = fplot(ax, @(t) cos(t), @(t) sin(t));
asserts.isequal(h1.ColorMode, 'auto');
asserts.isequal(h1.LineStyleMode, 'auto');
asserts.isequal(h1.SeriesIndex, 1);
asserts.isequal(h1.Color, ax.ColorOrder(1, :));
asserts.isequal(h2.ColorMode, 'auto');
asserts.isequal(h2.SeriesIndex, 2);
asserts.isequal(h2.Color, ax.ColorOrder(2, :));
asserts.isequal(h3.ColorMode, 'manual');
asserts.isequal(h3.LineStyleMode, 'manual');
asserts.isequal(h3.Color, [1 0 0]);
asserts.isequal(h3.LineStyle, '--');
asserts.isequal(h3.SeriesIndex, 3);
asserts.isequal(h4.ColorMode, 'auto');
asserts.isequal(h4.LineStyleMode, 'auto');
asserts.isequal(h4.SeriesIndex, 4);
asserts.isequal(h4.Color, ax.ColorOrder(4, :));
%=============================================================================
% a color or line style set later makes only that mode 'manual'
h2.Color = [0 0 1];
asserts.isequal(h2.ColorMode, 'manual');
asserts.isequal(h2.LineStyleMode, 'auto');
h1.LineStyle = ':';
asserts.isequal(h1.ColorMode, 'auto');
asserts.isequal(h1.LineStyleMode, 'manual');
h5 = fplot(ax, @tan, 'Color', 'g');
asserts.isequal(h5.ColorMode, 'manual');
asserts.isequal(h5.LineStyleMode, 'auto');
asserts.isequal(h5.Color, [0 1 0]);
close(f);
%=============================================================================
% the curve lies in the plane z = 0: one zero of ZData for each XData value
f = figure('Visible', 'off');
ax = axes(f);
h = fplot(ax, @sin);
asserts.isequal(size(h.ZData), size(h.XData));
asserts.isequal(h.ZData, zeros(size(h.XData)));
h.XRange = [0 1];
asserts.isequal(size(h.ZData), size(h.XData));
asserts.isequal(h.ZData, zeros(size(h.XData)));
p = fplot(ax, @(t) cos(t), @(t) sin(t));
asserts.isequal(size(p.ZData), size(p.XData));
asserts.isequal(p.ZData, zeros(size(p.XData)));
close(f);
%=============================================================================
% an auto color follows a new color order of the axes
f = figure('Visible', 'off');
ax = axes(f);
h = fplot(ax, @sin);
colororder(ax, [1 0 0; 0 1 0]);
asserts.isequal(h.ColorMode, 'auto');
asserts.isequal(h.Color, [1 0 0]);
close(f);
%=============================================================================
% a curve in space keeps the z of its function, a curve in the plane lies at z = 0
f = figure('Visible', 'off');
h = fplot3(@(t) cos(t), @(t) sin(t), @(t) t, [0 1]);
asserts.isapprox(h.ZData(end), 1, 1e-12);
h.TRange = [0 2];
asserts.isapprox(h.ZData(end), 2, 1e-12);
h2 = fplot(@(t) cos(t), @(t) sin(t), [0 1]);
asserts.isequal(h2.ZData, zeros(size(h2.XData)));
close(f);
%=============================================================================
