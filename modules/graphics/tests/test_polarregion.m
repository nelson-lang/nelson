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
% thetaregion / radiusregion / polarregion: shaded sectors of a polar axes
f = figure('Visible', 'off');
pax = polaraxes(f);
theta = linspace(0, 2 * pi, 50);
polarplot(pax, theta, 1 + 0.5 * sin(3 * theta));
t = thetaregion(pax, pi / 6, pi / 3);
assert_isequal(t.Type, 'polarregion');
assert_isequal(class(t), 'nelson.graphics.chart.decoration.PolarRegion');
assert_isapprox(t.ThetaSpan, [pi / 6, pi / 3], 1e-12);
assert_isequal(t.RadiusSpan, [-Inf Inf]);
assert_isapprox(t.FaceColor, [125 125 125] / 255, 1e-12);
assert_isequal(t.FaceAlpha, 0.3);
assert_isequal(t.EdgeColor, 'none');
assert_isequal(t.LineStyle, '-');
assert_isequal(t.LineWidth, 0.5);
assert_isequal(char(t.Clipping), 'on');
assert_isequal(t.Layer, 'bottom');
assert_isequal(t.FaceColorMode, 'auto');
assert_isequal(t.SeriesIndex, 'none');
assert_isequal(t.DisplayName, '');
assert_isequal(t.Parent, pax);
assert_isequal(pax.RLim, [0 1.5]);
r = radiusregion(pax, 0.5, 1);
assert_isequal(r.ThetaSpan, [-Inf Inf]);
assert_isequal(r.RadiusSpan, [0.5 1]);
p = polarregion(pax, [pi, 1.5 * pi], [0.2 0.8], 'FaceColor', 'r', 'DisplayName', 'zone');
assert_isapprox(p.ThetaSpan, [pi, 1.5 * pi], 1e-12);
assert_isequal(p.RadiusSpan, [0.2 0.8]);
assert_isequal(p.FaceColor, [1 0 0]);
assert_isequal(p.FaceColorMode, 'manual');
%=============================================================================
% several regions: matrices, pairs of vectors, a shared scalar bound
t2 = thetaregion(pax, [0 1; 2 3]);
assert_isequal(size(t2), [2 1]);
assert_isequal(t2(2).ThetaSpan, [1 3]);
t3 = thetaregion(pax, [0 1; 2 3; 4 5]);
assert_isequal(size(t3), [3 1]);
assert_isequal(t3(1).ThetaSpan, [0 1]);
r2 = radiusregion(pax, [0.1 0.3], [0.2 0.4]);
assert_isequal(size(r2), [2 1]);
assert_isequal(r2(2).RadiusSpan, [0.3 0.4]);
r4 = thetaregion(pax, [0.5 1], 'FaceColor', 'b');
assert_isequal(r4.FaceColor, [0 0 1]);
r3 = radiusregion(pax, [1 2], 3);
assert_isequal(size(r3), [1 2]);
assert_isequal(r3(2).RadiusSpan, [2 3]);
p2 = polarregion(pax, [0 2; 1 3], [0 1; 1 2]);
assert_isequal(size(p2), [1 2]);
assert_isequal(p2(2).ThetaSpan, [2 3]);
assert_isequal(p2(2).RadiusSpan, [1 2]);
t4 = thetaregion(pax, 2, 1);
assert_isequal(t4.ThetaSpan, [2 1]);
%=============================================================================
% the radius bounds widen the automatic radial limits, the angles do not
assert_isequal(pax.RLim, [0 3]);
pax3 = polaraxes(figure('Visible', 'off'));
radiusregion(pax3, 2, 4);
assert_isequal(pax3.RLim, [0 4]);
pax4 = polaraxes(figure('Visible', 'off'));
thetaregion(pax4, 0.5, 1);
assert_isequal(pax4.RLim, [0 1]);
assert_isequal(pax4.ThetaLim, [0 360]);
% a figure without axes gets a polar axes
f5 = figure('Visible', 'off');
h = thetaregion(0, 1);
assert_isequal(h.Parent.Type, 'polaraxes');
assert_isequal(h.Parent.Parent, f5);
%=============================================================================
% without hold the regions keep the plot; the next plot replaces them
pax6 = polaraxes(figure('Visible', 'off'));
polarplot(pax6, 1:3);
hold(pax6, 'off');
radiusregion(pax6, 1, 2);
assert_isequal(numel(findobj(pax6, 'Type', 'polarregion')), 1);
assert_isequal(numel(findobj(pax6, 'Type', 'line', '-not', 'Tag', '__nelson_polar_grid__')), 1);
polarplot(pax6, 1:4);
assert_istrue(isempty(findobj(pax6, 'Type', 'polarregion')));
%=============================================================================
% the regions are listed in the legend
pax7 = polaraxes(figure('Visible', 'off'));
polarplot(pax7, theta, ones(size(theta)));
thetaregion(pax7, 0, 1, 'DisplayName', 'sector');
lg = legend(pax7);
assert_isequal(numel(lg.String), 2);
assert_isequal(lg.String{2}, 'sector');
% the legend of a polar axes stands on its right, outside
assert_isequal(lg.Location, 'eastoutside');
lg2 = legend(polaraxes(figure('Visible', 'off')), 'Location', 'northeast');
assert_isequal(lg2.Location, 'northeast');
%=============================================================================
msg = 'Region bounds expected as two vectors of the same length, or as a 2-by-n or n-by-2 matrix.';
assert_checkerror('thetaregion(pax, 1)', msg, 'Nelson:graphics:polarRegionSyntax');
assert_checkerror('radiusregion(pax, [1 2], [3 4 5])', msg, 'Nelson:graphics:polarRegionSyntax');
assert_checkerror('radiusregion(pax, [1 2 3])', msg, 'Nelson:graphics:polarRegionSyntax');
msg = 'Theta and radius spans expected as two n-by-2 (or 2-by-n) matrices of the same size.';
assert_checkerror('polarregion(pax, [0 1 2], [0 1])', msg, 'Nelson:graphics:polarRegionSpans');
msg = 'Not enough input arguments.';
assert_checkerror('polarregion(pax, [1 2])', msg, 'Nelson:graphics:notEnoughInputs');
msg = 'Region bounds must be numeric.';
assert_checkerror('radiusregion(pax, ''a'', 2)', msg, 'Nelson:graphics:polarRegionNotNumeric');
msg = 'Invalid parameter/value pair arguments.';
assert_checkerror('thetaregion(pax, 1, 2, ''FaceAlpha'')', msg, 'Nelson:graphics:invalidNameValueArguments');
ax = axes(figure('Visible', 'off'));
msg = 'Polar regions need a polar axes as parent.';
assert_checkerror('thetaregion(ax, 1, 2)', msg, 'Nelson:graphics:polarRegionParent');
close all
%=============================================================================
