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
% The placement properties given to heatmap place the chart.
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
h = heatmap(f, magic(4), 'Position', [0.1 0.1 0.4 0.4]);
drawnow();
asserts.isapprox(h.Position, [0.1 0.1 0.4 0.4], 1e-12);
asserts.isequal(h.PositionConstraint, 'innerposition');
close(f);
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
h = heatmap(magic(4), 'OuterPosition', [0 0 0.5 1]);
drawnow();
asserts.isapprox(h.OuterPosition, [0 0 0.5 1], 1e-12);
asserts.isequal(h.PositionConstraint, 'outerposition');
asserts.istrue(h.Position(1) + h.Position(3) < 0.5);
close(f);
%=============================================================================
% Units first, then a position in those units
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
h = heatmap(magic(3), 'Units', 'pixels', 'Position', [20 30 200 150]);
drawnow();
asserts.isequal(h.Units, 'pixels');
asserts.isequal(h.Position, [20 30 200 150]);
close(f);
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
h = heatmap(magic(3), 'InnerPosition', [0.13 0.11 0.33466 0.815]);
drawnow();
asserts.isapprox(h.InnerPosition, [0.13 0.11 0.33466 0.815], 1e-12);
close(f);
%=============================================================================
