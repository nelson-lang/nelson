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
% bubblecloud chart properties: defaults of the reference, and their effect on
% the rendering.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
b = bubblecloud(f, [3 2 1], {'a', 'b', 'c'});
drawnow();
assert_istrue(max(abs(b.FontColor - [33 33 33] / 255)) < 1e-3);
assert_isequal(b.FontName, 'Helvetica');
assert_isequal(b.FontSize, 10);
assert_isequal(b.FaceAlpha, 0.6);
assert_isequal(char(b.LegendVisible), 'off');
assert_isequal(b.MaxDisplayBubbles, 1000);
assert_isequal(b.PositionConstraint, 'outerposition');
assert_isequal(size(b.ColorOrder), [7 3]);
assert_istrue(max(abs(b.ColorOrder(1, :) - [0.066 0.443 0.745])) < 1e-3);
%=============================================================================
before = nelson.graphics.internal.webDisplayList(f);
b.FaceAlpha = 0.3;
drawnow();
assert_isfalse(isequal(before, nelson.graphics.internal.webDisplayList(f)));
before = nelson.graphics.internal.webDisplayList(f);
b.FontSize = 20;
drawnow();
assert_isfalse(isequal(before, nelson.graphics.internal.webDisplayList(f)));
before = nelson.graphics.internal.webDisplayList(f);
b.MaxDisplayBubbles = 2;
drawnow();
assert_isfalse(isequal(before, nelson.graphics.internal.webDisplayList(f)));
b.EdgeColor = 'flat';
assert_isequal(b.EdgeColor, 'flat');
delete(f);
%=============================================================================
% faces take the ColorOrder color shown through FaceAlpha, labels FontColor,
% FontName and FontSize
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
b = bubblecloud(f, [3 2 1 5 4], {'a', 'b', 'c', 'd', 'e'});
drawnow();
ax = b.Children(1);
p = findobj(ax, 'Type', 'patch');
assert_isequal(numel(p), 5);
assert_isapprox(p(1).FaceColor, [0.066 0.443 0.745], 1e-6);
assert_isequal(p(1).FaceAlpha, 0.6);
t = findobj(ax, 'Type', 'text');
assert_istrue(max(abs(t(1).Color - [33 33 33] / 255)) < 1e-3);
assert_isequal(t(1).FontSize, 10);
b.FaceAlpha = 0.3;
b.FontSize = 16;
b.FontColor = [1 0 0];
b.FontName = 'Arial';
drawnow();
ax = b.Children(1);
p = findobj(ax, 'Type', 'patch');
t = findobj(ax, 'Type', 'text');
assert_isequal(p(1).FaceAlpha, 0.3);
assert_isequal(t(1).FontSize, 16);
assert_isequal(t(1).Color, [1 0 0]);
assert_isequal(t(1).FontName, 'Arial');
% the largest bubbles stay
b.MaxDisplayBubbles = 2;
drawnow();
t = findobj(b.Children(1), 'Type', 'text');
assert_isequal(sort(get(t, 'String'))', {'d', 'e'});
% the box frames the cloud without ticks
assert_istrue(max(abs(ax.XColor - [33 33 33] / 255)) < 1e-3);
assert_isequal(char(ax.Box), 'on');
assert_istrue(isempty(ax.XTick));
delete(f);
%=============================================================================
% a grouped cloud shows its legend; LegendVisible and ColorOrder act on it
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
b = bubblecloud(f, [3 2 1 4], {'a', 'b', 'c', 'd'}, categorical({'g1', 'g2', 'g1', 'g2'}));
drawnow();
assert_isequal(char(b.LegendVisible), 'on');
assert_isequal(numel(findobj(f, 'Type', 'legend')), 1);
b.LegendVisible = 'off';
drawnow();
assert_istrue(isempty(findobj(f, 'Type', 'legend')));
b.ColorOrder = [1 0 0; 0 0.6 0];
drawnow();
p = findobj(b.Children(1), 'Type', 'patch');
faces = cell2mat(get(p, 'FaceColor'));
assert_istrue(any(ismember(faces, [1 0 0], 'rows')));
assert_istrue(any(ismember(faces, [0 0.6 0], 'rows')));
delete(f);
%=============================================================================
% the chart properties are accepted as name-value arguments
f = figure('Visible', 'off');
b = bubblecloud(f, [1 2 3], 'FaceAlpha', 0.9, 'FontSize', 12, 'MaxDisplayBubbles', 2, ...
  'LegendVisible', 'on');
assert_isequal(b.FaceAlpha, 0.9);
assert_isequal(b.FontSize, 12);
assert_isequal(b.MaxDisplayBubbles, 2);
assert_isequal(char(b.LegendVisible), 'on');
assert_isequal(numel(findobj(b.Children(1), 'Type', 'patch')), 2);
delete(f);
%=============================================================================
%=============================================================================
