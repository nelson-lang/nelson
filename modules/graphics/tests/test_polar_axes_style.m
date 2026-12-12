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
% Style of a polar axes: grid colors blended by GridAlpha, GridLineStyle and
% LineWidth on rings and spokes, a solid rim, label fonts and rotation, minor grid,
% ruler properties and AffectAutoLimits of a plotted line.
%=============================================================================
f = figure('Visible', 'off');
pa = polaraxes(f);
polarplot(pa, 0:0.1:1, 1:11);
assert_isapprox(pa.GridAlpha, 0.15, 1e-12);
assert_isequal(pa.GridLineStyle, '-');
% default: rings and spokes in the axis color, blended with the white disc
assert_istrue(hasGridLine(pa, 0.15 * pa.ThetaColor + 0.85, '-', 0.5));
pa.GridColor = [1 0 0];
assert_isequal(pa.GridColorMode, 'manual');
assert_istrue(hasGridLine(pa, [1 0.85 0.85], '-', 0.5));
pa.GridAlpha = 0.5;
assert_istrue(hasGridLine(pa, [1 0.5 0.5], '-', 0.5));
pa.GridLineStyle = '--';
assert_istrue(hasGridLine(pa, [1 0.5 0.5], '--', 0.5));
pa.LineWidth = 2;
assert_istrue(hasGridLine(pa, [1 0.5 0.5], '--', 2));
assert_isapprox(pa.RAxis.LineWidth, 2, 1e-12);
assert_isapprox(pa.ThetaAxis.LineWidth, 2, 1e-12);
% the rim stays solid, ThetaAxis.LineWidth wide, ThetaColor at GridAlpha over the disc: no
% ring lies on RLim [0 12]
assert_istrue(hasGridLine(pa, 0.5 * pa.ThetaColor + 0.5, '-', 2));
close(f);
%=============================================================================
% RColor / ThetaColor color rings and spokes while GridColorMode is auto.
f = figure('Visible', 'off');
pa = polaraxes(f);
polarplot(pa, 0:0.1:1, 1:11);
pa.ThetaColor = [0 0 1];
assert_isequal(pa.GridColorMode, 'auto');
assert_istrue(hasGridLine(pa, [0.85 0.85 1], '-', 0.5));
pa.RAxis.Color = [1 0 0];
assert_isapprox(pa.RColor, [1 0 0], 1e-12);
assert_istrue(hasGridLine(pa, [1 0.85 0.85], '-', 0.5));
close(f);
%=============================================================================
% Fonts and rotation of the labels.
f = figure('Visible', 'off');
pa = polaraxes(f);
polarplot(pa, 0:0.1:1, 1:11);
pa.FontAngle = 'italic';
pa.FontWeight = 'bold';
pa.RTickLabelRotation = 30;
t = gridLabels(pa);
assert_istrue(all(strcmp(get(t, 'FontAngle'), 'italic')));
assert_istrue(all(strcmp(get(t, 'FontWeight'), 'bold')));
assert_isequal(pa.RAxis.FontAngle, 'italic');
assert_isequal(pa.ThetaAxis.FontAngle, 'italic');
r = labelByString(pa, '10');
assert_isapprox(r.Rotation, 30, 1e-12);
close(f);
%=============================================================================
% A ruler property stays on its ruler.
f = figure('Visible', 'off');
pa = polaraxes(f);
polarplot(pa, 0:0.1:1, 1:11);
pa.RAxis.FontWeight = 'bold';
pa.ThetaAxis.LineWidth = 2;
assert_isequal(pa.FontWeight, 'normal');
assert_isapprox(pa.LineWidth, 0.5, 1e-12);
assert_isequal(labelByString(pa, '10').FontWeight, 'bold');
assert_isequal(labelByString(pa, '90°').FontWeight, 'normal');
close(f);
%=============================================================================
% A TickLabelFormat given to a ruler replaces its automatic format.
f = figure('Visible', 'off');
pa = polaraxes(f);
polarplot(pa, 0:0.1:1, 1:11);
assert_isequal(pa.ThetaAxis.TickLabelFormat, '%g°');
pa.RAxis.TickLabelFormat = '%.3f';
assert_isequal(pa.RAxis.TickLabelFormat, '%.3f');
assert_isequal(pa.RAxis.TickLabelFormatMode, 'manual');
assert_isequal(pa.RTickLabel, {'0.000'; '5.000'; '10.000'});
pa.ThetaAxis.TickLabelFormat = '%.1f';
assert_istrue(~isempty(labelByString(pa, '90.0')));
pa.ThetaAxis.TickLabelFormatMode = 'auto';
assert_isequal(pa.ThetaAxis.TickLabelFormat, '%g°');
close(f);
%=============================================================================
% Minor grid: its own color, alpha and dotted line style.
f = figure('Visible', 'off');
pa = polaraxes(f);
polarplot(pa, 0:0.1:1, 1:11);
assert_isequal(pa.MinorGridLineStyle, ':');
pa.RMinorGrid = 'on';
pa.MinorGridColor = [0 0.5 0];
pa.MinorGridAlpha = 0.5;
assert_istrue(hasGridLine(pa, [0.5 0.75 0.5], ':', 0.5));
close(f);
%=============================================================================
% AffectAutoLimits 'off' keeps a line out of the automatic radial limits, given
% at creation or later; the radial data of a line moves the limits too.
f = figure('Visible', 'off');
pa = polaraxes(f);
polarplot(pa, 0:0.1:1, 1:11);
hold(pa, 'on');
h = polarplot(pa, 0:0.1:1, 3 * (1:11));
assert_isequal(pa.RLim, [0 35]);
h.AffectAutoLimits = 'off';
assert_isequal(pa.RLim, [0 12]);
h.AffectAutoLimits = 'on';
h.RData = 5 * (1:11);
assert_isequal(pa.RLim, [0 60]);
h2 = polarplot(pa, 0:0.1:1, 200 * (1:11), 'AffectAutoLimits', 'off');
assert_isequal(pa.RLim, [0 60]);
close(f);
%=============================================================================
% AlignVertexCenters moves the vertices of a line to pixel centers.
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f);
h = plot(ax, [0 1], [0.333 0.333]);
ax.XLim = [0 1];
ax.YLim = [0 1];
before = nelson.graphics.internal.webDisplayList(f);
h.AlignVertexCenters = 'on';
after = nelson.graphics.internal.webDisplayList(f);
assert_isfalse(isequal(before, after));
close(f);
%=============================================================================
function tf = hasGridLine(ax, color, lineStyle, lineWidth)
  tf = false;
  gh = findall(ax, 'Tag', '__nelson_polar_grid__', 'Type', 'line');
  for k = 1:numel(gh)
    if max(abs(gh(k).Color - color)) < 1e-3 && strcmp(gh(k).LineStyle, lineStyle) ...
        && abs(gh(k).LineWidth - lineWidth) < 1e-9
      tf = true;
      return
    end
  end
end
%=============================================================================
function t = gridLabels(ax)
  t = findall(ax, 'Tag', '__nelson_polar_grid__', 'Type', 'text');
end
%=============================================================================
function h = labelByString(ax, str)
  h = [];
  t = gridLabels(ax);
  for k = 1:numel(t)
    if strcmp(t(k).String, str)
      h = t(k);
      return
    end
  end
end
%=============================================================================
