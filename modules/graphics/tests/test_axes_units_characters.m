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
% axes, polaraxes and heatmap accept Units 'characters' (same character size as
% the figure and uicontrol).
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
f.Units = 'characters';
figureInCharacters = f.Position;
f.Units = 'pixels';
ax = axes(f);
ax.Units = 'characters';
assert_isequal(ax.Units, 'characters');
p = ax.Position;
assert_isapprox(p(3) / figureInCharacters(3), 0.775, 1e-6);
assert_isapprox(p(4) / figureInCharacters(4), 0.815, 1e-6);
drawnow();
% a position given in characters reads back the same, and maps to pixels
ax.Position = [10 5 20 10];
assert_isapprox(ax.Position, [10 5 20 10], 1e-9);
ax.Units = 'normalized';
assert_isapprox(ax.Position(3), 20 / figureInCharacters(3), 1e-6);
assert_isapprox(ax.Position(4), 10 / figureInCharacters(4), 1e-6);
delete(f);
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
pa = polaraxes(f);
pa.Units = 'characters';
assert_isequal(pa.Units, 'characters');
drawnow();
delete(f);
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
h = heatmap(f, magic(3));
h.Units = 'characters';
assert_isequal(h.Units, 'characters');
drawnow();
delete(f);
%=============================================================================
