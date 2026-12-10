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
% The axes makes room for the whole box of a 'latex' title, subtitle or label:
% a fraction takes more than a line. Positions as the reference lays them out.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
title(ax, '$\frac{p}{q}+\sqrt{w}$', 'Interpreter', 'latex', 'FontSize', 20);
drawnow();
asserts.isapprox(ax.Position, [0.1300 0.1100 0.7750 0.7173], 0, 8e-3);
asserts.isapprox(ax.TightInset, [0.0435 0.0484 0.0071 0.1715], 0, 8e-3);
%=============================================================================
clf(f);
ax = axes(f);
xlabel(ax, '$\frac{p}{q}$', 'Interpreter', 'latex', 'FontSize', 20);
ylabel(ax, '$\sqrt{\frac{a}{b}}$', 'Interpreter', 'latex', 'FontSize', 20);
drawnow();
asserts.isapprox(ax.Position, [0.1813 0.2077 0.7237 0.7173], 0, 8e-3);
%=============================================================================
clf(f);
ax = axes(f);
title(ax, 'Plain', 'FontSize', 14);
subtitle(ax, '$\frac{p}{q}$', 'Interpreter', 'latex', 'FontSize', 14);
drawnow();
asserts.isapprox(ax.Position, [0.1300 0.1100 0.7750 0.7100], 0, 8e-3);
t = ax.Title;
t.Units = 'pixels';
asserts.isapprox(t.Position(2), 350.6081, 0, 2);
%=============================================================================
% a title of one line takes the default room
clf(f);
ax = axes(f);
title(ax, '$x$', 'Interpreter', 'latex', 'FontSize', 14);
drawnow();
asserts.isapprox(ax.Position, [0.1300 0.1100 0.7750 0.8150], 0, 1e-4);
%=============================================================================
