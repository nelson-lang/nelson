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
sx = [-1.2 0.3 0.8 -0.4 1.9 0.1 -0.7 0.5 1.1 -1.6 0.2 0.9 -0.3 1.4 -0.9 0.6 -0.1 0.4 1.7 -0.5]';
sy = [0.7 -0.2 1.3 0.4 -1.1 0.9 0.2 -0.6 1.8 0.1 -0.4 1.0 0.5 -1.5 0.3 1.2 -0.8 0.6 2.1 -0.3]';
%=============================================================================
% The chart is drawn in the current figure and replaces its current axes or chart.
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
h = scatterhistogram(sx, sy);
asserts.isequal(h.Parent, f);
asserts.isfalse(isgraphics(ax));
h2 = scatterhistogram(sx, sy);
asserts.isfalse(isgraphics(h));
asserts.isequal(gca(), h2);
close(f);
%=============================================================================
% Defaults: automatic bins, limits tight to the data, probability histograms.
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
h = scatterhistogram(sx, sy);
asserts.isequal(h.XHistogramDirection, 'up');
asserts.isequal(h.YHistogramDirection, 'left');
asserts.isequal(h.NumBins, [4; 5]);
asserts.isequal(h.BinWidths, [1; 1]);
asserts.isequal(h.XLimits, [-1.6 1.9]);
asserts.isequal(h.YLimits, [-1.5 2.1]);
state = h.UserData;
asserts.isequal(state.XHistogram.BinEdges, [-2 -1 0 1 2]);
asserts.isequal(char(state.XHistogram.Normalization), 'probability');
asserts.isapprox(state.XHistogramAxes.YLim, [0 0.4], 1e-12);
% layout measured on the reference for a 560 x 420 figure
tol = 3e-3;
asserts.isapprox(h.Position, [0.0748 0.0802 0.7329 0.6446], tol);
asserts.isapprox(state.ScatterAxes.Position, h.Position, 1e-6);
asserts.isapprox(state.XHistogramAxes.Position, [0.0748 0.7416 0.7329 0.2088], tol);
asserts.isapprox(state.YHistogramAxes.Position, [0.8191 0.0802 0.1566 0.6446], tol);
asserts.isequal(char(state.ScatterAxes.Box), 'on');
asserts.isequal(char(state.XHistogramAxes.Box), 'off');
%=============================================================================
% Histogram directions flip the marginal axes.
h.XHistogramDirection = 'down';
asserts.isequal(char(state.XHistogramAxes.YDir), 'reverse');
asserts.isequal(char(state.XHistogramAxes.XAxisLocation), 'top');
h.YHistogramDirection = 'right';
asserts.isequal(char(state.YHistogramAxes.XDir), 'reverse');
asserts.isequal(char(state.YHistogramAxes.YAxisLocation), 'right');
%=============================================================================
% Location and proportion lay the chart out again.
h.ScatterPlotLocation = 'SouthEast';
asserts.isapprox(h.Position, [0.2582 0.0960 0.7180 0.6288], 6e-3);
asserts.isapprox(state.YHistogramAxes.Position(1), 0.0313, 2e-2);
h.ScatterPlotLocation = 'SouthWest';
h.ScatterPlotProportion = 0.5;
asserts.isapprox(h.Position, [0.0748 0.0802 0.5764 0.4359], tol);
h.ScatterPlotProportion = 0.75;
%=============================================================================
% A larger font leaves more room to the tick labels.
before = h.Position;
h.FontSize = 21;
asserts.isequal(state.ScatterAxes.FontSize, 21);
asserts.istrue(h.Position(2) > before(2));
close(f);
%=============================================================================
% New limits recompute the scatter ticks.
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
h = scatterhistogram(sx, sy);
state = h.UserData;
h.XLimits = [-2.128 5.604];
asserts.isequal(state.ScatterAxes.XLim, [-2.128 5.604]);
asserts.istrue(max(state.ScatterAxes.XTick) >= 5);
%=============================================================================
% Bars are filled with the series color and outlined in dark grey.
h.HistogramDisplayStyle = 'bar';
asserts.istrue(max(abs(state.XHistogram.FaceColor - h.Color)) < 2 / 255);
asserts.isapprox(state.XHistogram.EdgeColor, [0.129 0.129 0.129], 1e-12);
h.HistogramDisplayStyle = 'stairs';
asserts.istrue(max(abs(state.XHistogram.EdgeColor - h.Color)) < 2 / 255);
%=============================================================================
% The inner position keeps the scatter where it is: the histograms follow it.
h.PositionConstraint = 'innerposition';
inner = h.InnerPosition;
asserts.isapprox(state.ScatterAxes.Position, inner, 1e-6);
asserts.isapprox(state.XHistogramAxes.Position(4) * 420, ...
  min(inner(3) * 560, inner(4) * 420) / 3, 1);
close(f);
%=============================================================================
