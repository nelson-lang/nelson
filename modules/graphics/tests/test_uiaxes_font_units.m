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
% A uiaxes has its font in pixels (12). Its title and its texts are in pixels too, its
% ruler labels in points; a legend or a colorbar takes nine tenths of the axes size, in
% points.
%=============================================================================
f = uifigure('Visible', 'off', 'Position', [100 100 560 420]);
ax = uiaxes(f, 'Position', [41 31 400 300]);
assert_isequal(ax.FontUnits, 'pixels');
assert_isequal(ax.FontSize, 12);
assert_isequal(ax.Title.FontUnits, 'pixels');
assert_isapprox(ax.Title.FontSize, 13.2, 1e-9);
assert_isequal(ax.Subtitle.FontUnits, 'pixels');
assert_isapprox(ax.Subtitle.FontSize, 13.2, 1e-9);
assert_isequal(ax.XLabel.FontUnits, 'points');
assert_isapprox(ax.XLabel.FontSize, 9.9, 1e-9);
assert_isequal(ax.YLabel.FontUnits, 'points');
assert_isapprox(ax.YLabel.FontSize, 9.9, 1e-9);
% no ruler sizes the z label of a 2D view
assert_isequal(ax.ZLabel.FontUnits, 'pixels');
assert_isequal(ax.ZLabel.FontSize, 12);
t = text(ax, 0.5, 0.5, 'abc');
assert_isequal(t.FontUnits, 'pixels');
assert_isequal(t.FontSize, 12);
t = text(ax, 0.5, 0.5, 'abc', 'FontSize', 40);
assert_isequal(t.FontUnits, 'pixels');
assert_isequal(t.FontSize, 40);
t = text(ax, 0.5, 0.5, 'abc', 'FontUnits', 'points', 'FontSize', 40);
assert_isequal(t.FontUnits, 'points');
assert_isequal(t.FontSize, 40);
plot(ax, 1:3);
lg = legend(ax, 'a');
assert_isapprox(lg.FontSize, 8.1, 1e-9);
cb = colorbar(ax);
assert_isapprox(cb.FontSize, 8.1, 1e-9);
close(f);
%=============================================================================
% A size given to a label not shown yet is in pixels, like the font of the axes.
f = uifigure('Visible', 'off', 'Position', [100 100 560 420]);
ax = uiaxes(f, 'Position', [41 31 400 300]);
h = xlabel(ax, 'x', 'FontSize', 40);
assert_isequal(h.FontUnits, 'points');
assert_isapprox(h.FontSize, 30, 1e-9);
close(f);
f = uifigure('Visible', 'off', 'Position', [100 100 560 420]);
ax = uiaxes(f, 'Position', [41 31 400 300]);
h = ylabel(ax, 'y');
h.FontSize = 40;
h.FontSize = 20;
assert_isequal(h.FontUnits, 'points');
assert_isapprox(h.FontSize, 15, 1e-9);
close(f);
f = uifigure('Visible', 'off', 'Position', [100 100 560 420]);
ax = uiaxes(f, 'Position', [41 31 400 300]);
view(ax, 3);
h = zlabel(ax, 'z', 'FontSize', 40);
assert_isequal(h.FontUnits, 'points');
assert_isapprox(h.FontSize, 30, 1e-9);
close(f);
% font units given with the size are the ones of the size
f = uifigure('Visible', 'off', 'Position', [100 100 560 420]);
ax = uiaxes(f, 'Position', [41 31 400 300]);
h = xlabel(ax, 'x', 'FontUnits', 'points', 'FontSize', 40);
assert_isequal(h.FontUnits, 'points');
assert_isapprox(h.FontSize, 40, 1e-9);
h = ylabel(ax, 'y', 'FontSize', 40, 'FontUnits', 'pixels');
assert_isequal(h.FontUnits, 'pixels');
assert_isapprox(h.FontSize, 40, 1e-9);
close(f);
%=============================================================================
% Once the label was shown, or its font read, a size is in the units of the label.
f = uifigure('Visible', 'off', 'Position', [100 100 560 420]);
ax = uiaxes(f, 'Position', [41 31 400 300]);
h = xlabel(ax, 'x');
drawnow();
h.FontSize = 40;
assert_isequal(h.FontUnits, 'points');
assert_isapprox(h.FontSize, 40, 1e-9);
close(f);
f = uifigure('Visible', 'off', 'Position', [100 100 560 420]);
ax = uiaxes(f, 'Position', [41 31 400 300]);
assert_isapprox(ax.XLabel.FontSize, 9.9, 1e-9);
h = xlabel(ax, 'x', 'FontSize', 20);
assert_isapprox(h.FontSize, 20, 1e-9);
close(f);
% a drawnow before the label exists for the user changes nothing
f = uifigure('Visible', 'off', 'Position', [100 100 560 420]);
ax = uiaxes(f, 'Position', [41 31 400 300]);
drawnow();
h = xlabel(ax, 'x', 'FontSize', 40);
assert_isapprox(h.FontSize, 30, 1e-9);
close(f);
%=============================================================================
% The title of a uiaxes takes its sizes in pixels.
f = uifigure('Visible', 'off', 'Position', [100 100 560 420]);
ax = uiaxes(f, 'Position', [41 31 400 300]);
h = title(ax, 'T', 'FontSize', 20);
assert_isequal(h.FontUnits, 'pixels');
assert_isequal(h.FontSize, 20);
% the axes size wins over the labels
ax.FontSize = 20;
assert_isapprox(h.FontSize, 22, 1e-9);
assert_isapprox(ax.XLabel.FontSize, 16.5, 1e-9);
close(f);
%=============================================================================
