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
% Limits, ticks and tick labels given to polaraxes at its creation are kept, as when
% they are set afterwards. Values of the reference.
f = figure('Visible', 'off');
p = polaraxes(f, 'RTickLabel', {});
assert_isequal(char(p.RTickLabelMode), 'manual');
assert_isequal(numel(p.RTickLabel), 0);
p = polaraxes(f, 'RTick', [0.5 1]);
assert_isequal(char(p.RTickMode), 'manual');
assert_isequal(p.RTick, [0.5 1]);
p = polaraxes(f, 'ThetaLim', [0 180]);
assert_isequal(char(p.ThetaLimMode), 'manual');
assert_isequal(p.ThetaLim, [0 180]);
assert_isequal(p.ThetaTick, [0 30 60 90 120 150 180]);
p = polaraxes(f, 'RLim', [0 5]);
assert_isequal(char(p.RLimMode), 'manual');
assert_isequal(p.RLim, [0 5]);
assert_isequal(p.RTick, [0 1 2 3 4 5]);
p = polaraxes(f, 'ThetaTick', [0 90 180 270], 'ThetaTickLabel', {'E', 'N', 'W', 'S'});
assert_isequal(p.ThetaTick, [0 90 180 270]);
assert_isequal(p.ThetaTickLabel, {'E'; 'N'; 'W'; 'S'});
% colors given at the creation reach the grid, and the rim is ThetaColor at GridAlpha over the
% outer ring (reference)
p = polaraxes(f, 'RColor', [0 0 1], 'ThetaColor', [1 0 0]);
parts = p.UserData.GridParts;
assert_isapprox(parts.RGrid.Color, 0.15 * [0 0 1] + 0.85, 1e-12);
assert_isapprox(parts.ThetaGrid.Color, 0.15 * [1 0 0] + 0.85, 1e-12);
assert_isapprox(parts.Rim.Color, 0.15 * [1 0 0] + 0.85 * (0.15 * [0 0 1] + 0.85), 1e-12);
% without a ring on the limit the rim lies over the disc
p = polaraxes(f, 'RLim', [0 1.1], 'RTick', [0 0.5 1]);
parts = p.UserData.GridParts;
assert_isapprox(parts.Rim.Color, 0.15 * p.ThetaColor + 0.85, 1e-12);
% without values the defaults stay
p = polaraxes(f);
assert_isequal(char(p.RTickMode), 'auto');
assert_isequal(p.ThetaLim, [0 360]);
assert_isequal(p.RLim, [0 1]);
close(f);
%=============================================================================
