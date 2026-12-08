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
% A ruler set to Visible 'off' hides its line, ticks and tick labels and its
% label; the grid stays, and the room of its tick labels is kept.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
plot(ax, 1:10);
xlabel(ax, 'x');
drawnow();
position = ax.Position;
assert_isapprox(ax.TightInset(2) * 420, 37.667, 0.01);
ax.XAxis.Visible = 'off';
drawnow();
assert_isequal(char(ax.XAxis.Visible), 'off');
assert_isequal(char(ax.XLabel.Visible), 'off');
% the hidden label takes no room, the tick labels keep theirs
assert_isapprox(ax.TightInset(2) * 420, 20.333, 0.01);
assert_isequal(ax.Position, position);
ax.XAxis.Visible = 'on';
drawnow();
assert_isequal(char(ax.XLabel.Visible), 'on');
% a label hidden by itself leaves the ruler shown
ax.XLabel.Visible = 'off';
assert_isequal(char(ax.XAxis.Visible), 'on');
drawnow();
assert_isapprox(ax.TightInset(2) * 420, 20.333, 0.01);
delete(f);
%=============================================================================
% a label given to a hidden ruler stays hidden
f = figure('Visible', 'off');
ax = axes(f);
ax.YAxis.Visible = 'off';
drawnow();
ylabel(ax, 'y');
drawnow();
assert_isequal(char(ax.YLabel.Visible), 'off');
ax.YAxis.Visible = 'on';
drawnow();
assert_isequal(char(ax.YLabel.Visible), 'on');
delete(f);
%=============================================================================
% the grid of a hidden ruler is still drawn
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f, 'Units', 'pixels', 'Position', [60 40 300 200]);
plot(ax, 1:4, [16 5 9 4]);
grid(ax, 'on');
ax.XAxis.Visible = 'off';
ax.YAxis.Visible = 'off';
frame = getframe(f);
img = double(frame.cdata(:, :, 1));
% columns of the plot box crossed by a vertical grid line from top to bottom
rows = 300 - (60:220) + 1;
gridColumns = find(all(img(rows, 70:350) < 240, 1));
assert_istrue(numel(gridColumns) >= 3);
% no tick label left of the plot box
assert_istrue(all(img(:, 1:50) > 200, 'all'));
delete(f);
%=============================================================================
