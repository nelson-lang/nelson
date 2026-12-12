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
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
% y = f(x): 434 points over [-2*pi, 2*pi], the expression as TeX title
h = ezplot('sin(x)');
ax = gca();
asserts.isequal(h.Type, 'line');
asserts.isequal(numel(h.XData), 434);
asserts.isapprox(h.XData([1, end]), [-2 * pi, 2 * pi], 1e-14);
asserts.isapprox(h.YData, sin(h.XData), 1e-14);
asserts.isequal(ax.Title.String, '{sin}({x})');
asserts.isequal(ax.XLabel.String, '{x}');
asserts.isequal(ax.YLabel.String, '');
asserts.isapprox(ax.XLim, [-2 * pi, 2 * pi], 1e-14);
asserts.isequal(ax.YLimMode, 'manual');
% the range of the values plus a margin
assert_isapprox(ax.YLim, [-1.2307, 1.2307], 0, 0.01);
asserts.istrue(ax.Box == 'on');
%=============================================================================
% a domain, a function handle
clf(f);
h = ezplot(@(x) x.^2, [-2 3]);
ax = gca();
asserts.isequal(ax.Title.String, '{x}^{2}');
asserts.isapprox(ax.XLim, [-2, 3], 1e-14);
assert_isapprox(ax.YLim, [-0.68711, 9.6871], 0, 0.1);
clf(f);
ezplot(@sin);
asserts.isequal(get(get(gca(), 'Title'), 'String'), '{sin}');
% a constant expression
clf(f);
h = ezplot('2');
asserts.isequal(numel(h.YData), 434);
asserts.isequal(ylim(), [1, 3]);
%=============================================================================
% near a pole the curve is broken and the limits leave the pole out
clf(f);
h = ezplot('tan(x)');
asserts.istrue(sum(isnan(h.YData)) >= 4);
asserts.istrue(all(abs(ylim()) < 10));
% where the function is complex the domain shrinks to its real part
clf(f);
h = ezplot('sqrt(x)');
asserts.isapprox(h.XData([1, end]), [0, 2 * pi], 1e-9);
asserts.istrue(isreal(h.YData));
%=============================================================================
% f(x, y) = 0: a zero level contour on a 251 x 251 grid
clf(f);
h = ezplot('x^2 + y^2 - 1');
ax = gca();
asserts.isequal(h.Type, 'contour');
asserts.isequal(h.LevelList, 0);
asserts.isequal(size(h.ZData), [251, 251]);
asserts.isequal(ax.Title.String, '{x}^{2} + {y}^{2} - {1} = {0}');
asserts.isequal(ax.XLabel.String, '{x}');
asserts.isequal(ax.YLabel.String, '{y}');
asserts.isapprox([ax.XLim, ax.YLim], [-2 * pi, 2 * pi, -2 * pi, 2 * pi], 1e-14);
clf(f);
ezplot(@(x, y) x.^2 - y.^3, [-1 2 -3 4]);
ax = gca();
asserts.isequal(ax.Title.String, '{x}^{2}-{y}^{3} = {0}');
asserts.isapprox([ax.XLim, ax.YLim], [-1, 2, -3, 4], 1e-14);
%=============================================================================
% x(t), y(t): 300 values of t, equal units, x widened to fill the plot box
clf(f);
h = ezplot('cos(t)', 'sin(t)');
ax = gca();
asserts.isequal(numel(h.XData), 300);
asserts.isequal(ax.Title.String, 'x = {cos}({t}), y = {sin}({t})');
asserts.isequal(ax.XLabel.String, 'x');
asserts.isequal(ax.YLabel.String, 'y');
asserts.isequal(ax.DataAspectRatioMode, 'manual');
asserts.isapprox(ax.YLim, [-1, 1], 1e-4);
pixels = getpixelposition(ax);
asserts.isapprox(diff(ax.XLim) / diff(ax.YLim), pixels(3) / pixels(4), 1e-10);
clf(f);
h = ezplot(@(t) t.*cos(t), @(t) t.*sin(t), [0 4*pi]);
asserts.isapprox(h.XData([1, end]), [0, 4 * pi], 1e-12);
%=============================================================================
% held axes: the next color of the cycle, the limits of the new curve
clf(f);
h1 = ezplot('sin(x)');
hold on;
h2 = ezplot('cos(x)');
hold off;
asserts.isfalse(isequal(h1.Color, h2.Color));
asserts.isequal(get(get(gca(), 'Title'), 'String'), '{cos}({x})');
% an axes argument
clf(f);
ax2 = axes(f);
h = ezplot(ax2, 'x^3');
asserts.isequal(h.Parent, ax2);
close(f);
%=============================================================================
msg = 'The function must be a text expression or a function handle.';
assert_checkerror('ezplot(3)', msg, 'Nelson:ezplot:invalidExpression');
assert_checkerror('ezplot()', 'Not enough input arguments.', 'Nelson:ezplot:notEnoughInputs');
msg = 'The domain must be a vector of 2 finite values.';
assert_checkerror('ezplot(''sin(x)'', [1 2 3])', msg, 'Nelson:ezplot:invalidDomain');
close all;
%=============================================================================
