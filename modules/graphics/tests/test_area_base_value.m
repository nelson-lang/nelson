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
f = figure('Visible', 'off');
ax = axes(f);
%=============================================================================
% the first series spans from the base value to its data
h = area(ax, 1:3);
drawnow();
assert_isequal(ax.YLim, [0 3]);
h.BaseValue = 1;
drawnow();
assert_isequal(ax.YLim, [1 3]);
assert_isequal(h.Vertices(:, 2)', [1 2 3 1 1 1]);
h.BaseValue = 2;
drawnow();
assert_isequal(ax.YLim, [1 3]);
cla(ax);
h = area(ax, 1:3, 1);
drawnow();
assert_isequal(ax.YLim, [1 3]);
%=============================================================================
% the areas of an axes share the base value, the series stack on the first one
cla(ax);
h = area(ax, [1 2; 2 1; 3 2]);
h(2).BaseValue = 1;
drawnow();
assert_isequal([h.BaseValue], [1 1]);
assert_isequal(ax.YLim, [1 5]);
assert_isequal(h(2).Vertices(:, 2)', [3 3 5 3 2 1]);
h(1).YData = [2 2 2];
drawnow();
assert_isequal(ax.YLim, [1 4]);
assert_isequal(h(2).Vertices(:, 2)', [4 3 4 2 2 2]);
% a new area takes the shared base value, an explicit one updates all of them
hold(ax, 'on');
h3 = area(ax, [1 1 1]);
assert_isequal(h3.BaseValue, 1);
h4 = area(ax, [1 1 1], 0.5);
assert_isequal([h.BaseValue, h3.BaseValue, h4.BaseValue], [0.5 0.5 0.5 0.5]);
assert_isequal(h3.Vertices(:, 2)', [1 1 1 0.5 0.5 0.5]);
delete(f);
%=============================================================================
