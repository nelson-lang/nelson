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
% A tiled layout held by a panel or a tab places its tiles in the content area of
% that container.
%=============================================================================
figureSize = [560 420];
panelPosition = [41 31 480 360];
f = figure('Visible', 'off', 'Position', [100 100 figureSize], 'Color', [1 1 1]);
p = uipanel('Parent', f, 'Units', 'pixels', 'Position', panelPosition, 'BorderType', 'none', ...
  'BackgroundColor', [0 1 0]);
t = tiledlayout(p, 2, 2);
assert_isequal(t.Parent, p);
assert_isequal(t.GridSize, [2 2]);
ax = nexttile(t, 4);
assert_isequal(ax.Parent, t);
assert_isequal(gca(), ax);
% same normalized tile as in a figure
g = figure('Visible', 'off', 'Position', [100 100 figureSize]);
tg = tiledlayout(g, 2, 2);
axg = nexttile(tg, 4);
assert_isapprox(ax.Position, axg.Position, 1e-9);
close(g);
% in pixels the tile is in the panel, then shifted by the panel origin in the figure
inPanel = getpixelposition(ax);
assert_isapprox(inPanel(3:4), ax.Position(3:4) .* panelPosition(3:4), 1e-6);
inFigure = getpixelposition(ax, true);
assert_isapprox(inFigure, inPanel + [panelPosition(1:2) - 1, 0, 0], 1e-6);
% the tile is drawn where its position says
set(ax, 'Color', [1 0 0], 'XTick', [], 'YTick', []);
drawnow();
frame = getframe(ax);
cdata = frame.cdata;
assert_istrue(all(abs([size(cdata, 2), size(cdata, 1)] - inFigure(3:4)) <= 1));
tileColor = cdata(:, :, 1) > 200 & cdata(:, :, 2) < 60 & cdata(:, :, 3) < 60;
assert_istrue(sum(tileColor(:)) > 0.95 * numel(tileColor));
%=============================================================================
% the legend and the colorbar of a tile are held by the panel, like those of an axes of it
ax2 = nexttile(t, 1);
plot(ax2, magic(3));
lg = legend(ax2, 'a', 'b', 'c');
cb = colorbar(ax2);
assert_isequal(lg.Parent, p);
assert_isequal(cb.Parent, p);
%=============================================================================
% a new layout replaces the axes and the layouts of the panel, not those of the figure
other = axes('Parent', f, 'Position', [0.01 0.01 0.05 0.05]);
t2 = tiledlayout(p, 1, 2);
assert_isfalse(isvalid(t));
assert_isfalse(isvalid(ax));
assert_istrue(isvalid(other));
assert_isequal(t2.Parent, p);
inPanelAxes = axes('Parent', p);
t3 = tiledlayout(1, 2, 'Parent', p);
assert_isfalse(isvalid(t2));
assert_isfalse(isvalid(inPanelAxes));
assert_isequal(t3.Parent, p);
assert_isequal(t3.GridSize, [1 2]);
close(f);
%=============================================================================
% a tab holds a layout too
f = figure('Visible', 'off', 'Position', [100 100 figureSize]);
group = uitabgroup('Parent', f);
tab = uitab('Parent', group, 'Title', 'A');
t = tiledlayout(tab, 1, 2);
assert_isequal(t.Parent, tab);
ax = nexttile(t);
assert_isequal(ax.Parent, t);
tabOrigin = getpixelposition(tab, true);
inFigure = getpixelposition(ax, true);
assert_istrue(all(inFigure(1:2) > tabOrigin(1:2)));
%=============================================================================
% other objects cannot hold a layout
invalidParent = getString(message('Nelson:tiledlayout:invalidParent'));
bg = uibuttongroup('Parent', f);
assert_checkerror('tiledlayout(bg, 1, 2);', invalidParent);
assert_checkerror('tiledlayout(1, 2, ''Parent'', bg);', invalidParent);
assert_checkerror('tiledlayout(1, 2, ''Parent'', 42);', invalidParent);
close(f);
%=============================================================================
