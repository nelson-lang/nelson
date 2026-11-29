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
% The outer box of an axes placed by its Position: on each side, the larger of the loose
% margin and the room its decorations take. In normalized units the loose margins are
% shares of the outer box without decorations (13 %, 11 %, 9.5 % and 7.5 %, or those of
% the grid cell of a subplot); in pixels they are those shares of the figure.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes('Parent', f, 'Position', [0.2 0.2 0.6 0.6]);
plot(ax, 1:10);
drawnow();
asserts.isapprox(ax.OuterPosition, [0.0993548 0.119018 0.774194 0.736196], 1e-6);
xlabel(ax, 'x');
title(ax, 'T');
drawnow();
outer = ax.OuterPosition;
asserts.isapprox(outer([1 3]), [0.0993548 0.774194], 1e-6);
asserts.isapprox(outer(2) + outer(4), 0.2 + 0.6 + 0.075 * 0.6 / 0.815, 1e-6);
asserts.isapprox(outer(2), 0.2 - ax.TightInset(2), 1e-6);
close(f);
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes('Parent', f);
plot(ax, 1:10);
ax.Units = 'pixels';
ax.Position = [50 60 300 200];
asserts.isapprox(ax.OuterPosition, [-22.8 13.8 426 277.7], 1e-9);
close(f);
%=============================================================================
% {subplot grid and cell, with a plot, OuterPosition}
cases = { ...
  [2 2 1], false, [0.0789601 0.549185 0.392614 0.406287]; ...
  [2 2 1], true, [0.0789601 0.541615 0.398199 0.413857]; ...
  [2 2 4], true, [0.534263 0.0654626 0.409654 0.404885]; ...
  [1 2 1], false, [0.0789601 0 0.392614 1]; ...
  [1 3 2], true, [0.382345 0 0.25309 1]; ...
  [3 1 2], true, [0 0.374077 1 0.265577]; ...
  [3 3 5], false, [0.397946 0.396931 0.228827 0.235492]};
for k = 1:size(cases, 1)
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  grid = cases{k, 1};
  ax = subplot(grid(1), grid(2), grid(3));
  if cases{k, 2}
    plot(ax, 1:10);
  else
    set(ax, 'XTick', [], 'YTick', []);
  end
  drawnow();
  asserts.isapprox(ax.OuterPosition, cases{k, 3}, 1e-5);
  close(f);
end
