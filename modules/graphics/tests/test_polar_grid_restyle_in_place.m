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
% Grid colors, alphas and line styles of a polar axes restyle the grid lines in
% place; the result is the grid drawn with these properties from the start.
%=============================================================================
f = figure('Visible', 'off');
pax = polaraxes(f);
polarplot(pax, 0:0.1:6, (0:0.1:6) / 6);
pax.RMinorGrid = 'on';
pax.ThetaMinorGrid = 'on';
drawnow();
before = pax.UserData.GridHandles;
pax.GridColor = [1 0 0];
pax.GridAlpha = 0.5;
pax.GridLineStyle = ':';
pax.MinorGridColor = [0 0 1];
pax.MinorGridAlpha = 0.3;
pax.MinorGridLineStyle = '--';
drawnow();
parts = pax.UserData.GridParts;
% the same objects
assert_isequal(pax.UserData.GridHandles, before);
assert_isapprox(parts.RGrid.Color, [1 0.5 0.5], 1e-12);
assert_isapprox(parts.ThetaGrid.Color, [1 0.5 0.5], 1e-12);
assert_isapprox(parts.Rim.Color, 0.5 * pax.ThetaColor + 0.5 * [1 0.5 0.5], 1e-12);
assert_isequal(parts.RGrid.LineStyle, ':');
assert_isequal(parts.Rim.LineStyle, '-');
assert_isapprox(parts.RMinorGrid.Color, [0.7 0.7 1], 1e-12);
assert_isequal(parts.ThetaMinorGrid.LineStyle, '--');
% the grid drawn again gives the same lines
rColor = parts.RGrid.Color;
rMinorColor = parts.RMinorGrid.Color;
pax.ThetaDir = 'clockwise';
pax.ThetaDir = 'counterclockwise';
drawnow();
rebuilt = pax.UserData.GridParts;
assert_isfalse(isequal(pax.UserData.GridHandles, before));
assert_isequal(rebuilt.RGrid.Color, rColor);
assert_isequal(rebuilt.RMinorGrid.Color, rMinorColor);
assert_isequal(rebuilt.ThetaMinorGrid.LineStyle, '--');
% back to the automatic color: the grid follows RColor and ThetaColor again
pax.GridColorMode = 'auto';
drawnow();
assert_isapprox(pax.UserData.GridParts.RGrid.Color, [33 33 33] / 255 * 0.5 + 0.5, 1e-12);
close(f);
%=============================================================================
