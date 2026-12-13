%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
p = [0 0; 1 0; 1 1; 0 1];
f = scatteredInterpolant(p, p(:, 1) + p(:, 2), 'nearest');
asserts.isequal(evaluate(f, [0.9 0.9]), 2);
asserts.isequal(f(0.9, 0.9), 2);
%=============================================================================
% Linear interpolant queried with one array per dimension.
f = scatteredInterpolant(p, p(:, 1) + p(:, 2));
asserts.isequal(f(0.25, 0.25), 0.5);
%=============================================================================
% Collinear (degenerate) points warn and return empty instead of erroring.
lastwarn('');
pc = [0 0; 1 1; 2 2; 3 3];
fc = scatteredInterpolant(pc, [1; 2; 3; 4]);
msg = lastwarn();
asserts.isequal(msg, _('The underlying triangulation is empty - the points may be collinear.'));
asserts.istrue(isempty(fc(1.5, 1.5)));
%=============================================================================
% 'nearest' extrapolates by default; with 'none' a query outside the convex hull gives NaN
x = [0; 1; 0; 1; 0.3; 0.6; 0.8; 0.2; 0.5];
y = [0; 0; 1; 1; 0.4; 0.7; 0.1; 0.9; 0.5];
v = 2 * x - 3 * y + 1;
F = scatteredInterpolant(x, y, v, 'nearest');
asserts.isequal(F.ExtrapolationMethod, 'nearest');
asserts.isapprox(F([0.5, 1.5, 1], [0.5, 0.9, 0.5]), [0.5, 0, 2.3], 1e-12);
F = scatteredInterpolant(x, y, v, 'nearest', 'none');
asserts.isequal(F.ExtrapolationMethod, 'none');
vq = F([0.5, 1.5, 1, 1 + 1e-9, 1 - 1e-12, 0.5], [0.5, 0.9, 0.5, 0.5, 0.5, -1e-9]);
asserts.isequal(isnan(vq), [false, true, false, true, false, true]);
asserts.isapprox(vq([1, 3, 5]), [0.5, 2.3, 0.1], 1e-12);
F = scatteredInterpolant(x, y, v);
asserts.isequal(F.ExtrapolationMethod, 'linear');
asserts.isapprox(F(1.5, 0.9), 1.3, 1e-12);
F.ExtrapolationMethod = 'none';
asserts.istrue(isnan(F(1.5, 0.9)));
%=============================================================================
% the last of several equally near points gives the value, a NaN query gives NaN
p = [0 0; 2 0; 0 2; 2 2; 1 1];
F = scatteredInterpolant(p, (1:5)', 'nearest');
asserts.isequal(F([1, 1, 0, 2, 3, 1.5], [0, 2, 1, 1, 3, 0.5]), [5, 5, 5, 5, 4, 5]);
asserts.isequal(isnan(F([NaN, 1, 0.1], [1, NaN, 0.1])), [true, true, false]);
F = scatteredInterpolant(p, (1:5)', 'linear', 'nearest');
asserts.isequal(F([1, -1, 3, 1], [-1, 1, 1, 3]), [2, 3, 4, 4]);
asserts.isapprox(F([0.1, NaN], [0.1, 1]), [1.4, NaN], 1e-12);
%=============================================================================
% collinear points also leave 'nearest' without a result
lastwarn('');
fc = scatteredInterpolant(pc, [1; 2; 3; 4], 'nearest');
asserts.isequal(lastwarn(), _('The underlying triangulation is empty - the points may be collinear.'));
asserts.istrue(isempty(fc(1.4, 1.4)));
%=============================================================================
% the convex hull is tested exactly: a point one ulp outside it gives NaN
p = [0 0; 1 0; 0 1; 1 1; 0.5 0.5];
F = scatteredInterpolant(p, (1:5)', 'linear', 'none');
q = [1, 0.5; 1 + eps, 0.5; 0.5, -eps(0.5) / 4; 0.5, 0; 1, 1];
asserts.isequal(isnan(F(q)), [false; true; true; false; false]);
F = scatteredInterpolant(p, (1:5)', 'nearest', 'none');
asserts.isequal(isnan(F(q)), [false; true; true; false; false]);
% points of an oblique edge are inside only when they are exactly on it or inside
p2 = [0 0; 3 1; 1 3; 1 1];
s = [0.125; 0.25; 0.5; 0.75];
G = scatteredInterpolant(p2, (1:4)', 'linear', 'none');
asserts.istrue(~any(isnan(G([3 - 2 * s, 1 + 2 * s]))));
asserts.istrue(all(isnan(G([3 - 2 * s + 4 * eps, 1 + 2 * s]))));
% far from the origin, points on the hull are still found
p3 = [1e6 1e6; 1e6 + 20, 1e6; 1e6, 1e6 + 20; 1e6 + 7, 1e6 + 5];
H = scatteredInterpolant(p3, sum(p3, 2), 'linear', 'none');
asserts.isapprox(H([1e6 + 10, 1e6; 1e6, 1e6 + 5; 1e6 + 10, 1e6 + 10]), [2e6 + 10; 2e6 + 5; 2e6 + 20], 1e-6);
asserts.istrue(isnan(H(1e6 + 10, 1e6 - 1e-10)));
% 3-D: a point on a facet is inside, a point just beyond it is not
p4 = [0 0 0; 4 0 0; 0 4 0; 0 0 4; 1 1 1];
K = scatteredInterpolant(p4, (1:5)', 'linear', 'none');
asserts.isequal(isnan(K([1 1 2; 1 1 2 + 4 * eps; 1 1 0; 1 1 -eps])), [false; true; false; true]);
%=============================================================================
% identical points keep their first occurrence and the mean of their values, with a warning
x = [0; 1; 0; 1; 0.3; 0.6; 0.8; 0.2; 0.5];
y = [0; 0; 1; 1; 0.7; 0.2; 0.55; 0.35; 0.95];
z = [1; 2; -1; 0.5; 3; 0.25; -2; 1.5; 0.75];
lastwarn('');
F = scatteredInterpolant([0.3; x; 0.3], [0.7; y; 0.7], [10; z; 5]);
asserts.isequal(lastwarn(), _('Duplicate data points have been merged and their values averaged.'));
asserts.isequal(F.Points, [0.3, 0.7; x([1:4, 6:9]), y([1:4, 6:9])]);
asserts.isequal(F.Values, [6; z([1:4, 6:9])]);
asserts.isapprox(F([0.3; 0.31; 0.5], [0.7; 0.7; 0.5]), [6; 5.8201612903225808; 2.4756097560975614], 1e-13);
% two groups of identical points, one of them on a corner of the hull
F = scatteredInterpolant([x; 0.3; 0; 0.3], [y; 0.7; 0; 0.7], [z; 5; 4; -1], 'nearest');
asserts.isequal(size(F.Points), [9, 2]);
asserts.isequal(F.Values([1, 5]), [2.5; 7 / 3]);
asserts.isequal(F([0.3, 0.31, 2, -1], [0.7, 0.7, 2, -1]), [7 / 3, 7 / 3, 0.5, 2.5]);
% a NaN value stays NaN after averaging, complex values are averaged
F = scatteredInterpolant([x; 0.3], [y; 0.7], [z; NaN], 'nearest');
asserts.isequal(isnan(F.Values.'), [false(1, 4), true, false(1, 4)]);
F = scatteredInterpolant([x; 0.3], [y; 0.7], complex([z; 5], [zeros(9, 1); 2]), 'nearest');
asserts.isequal(F(0.3, 0.7), complex(4, 1));
% -0 and 0 are the same coordinate, points one ulp apart are kept apart
F = scatteredInterpolant([x; -0], [y; 0], [z; 9]);
asserts.isequal(F(0, 0), 5);
lastwarn('');
F = scatteredInterpolant([x; 0.3 + eps(0.3)], [y; 0.7], [z; 5]);
asserts.isequal(lastwarn(), '');
asserts.isequal(size(F.Points, 1), 10);
% 3-D points
P = [0 0 0; 1 0 0; 0 1 0; 0 0 1; 1 1 1; 0.2 0.3 0.1; 0.2 0.3 0.1];
F = scatteredInterpolant(P, [1; 2; 3; 4; 5; 6; 8]);
asserts.isequal(F.Values, [1; 2; 3; 4; 5; 7]);
asserts.isapprox(F([0.2 0.3 0.1; 0.25 0.3 0.1]), [7; 6.6249999999999991], 1e-13);
%=============================================================================
% one value per point and finite coordinates are required
msg = _('The number of data points and values must match.');
id = 'Nelson:scatteredInterpolant:pointsValuesMismatch';
asserts.checkerror('scatteredInterpolant([0; 1; 0; 1; 0.3], [0; 0; 1; 1; 0.7], [1; 2; 3; 4])', msg, id);
asserts.checkerror('scatteredInterpolant([0 0; 1 0; 0 1], [1; 2; 3; 4])', msg, id);
msg = _('Data point coordinates must be finite.');
id = 'Nelson:scatteredInterpolant:nonFiniteCoordinates';
asserts.checkerror('scatteredInterpolant([0; 1; 0; NaN], [0; 0; 1; 1], [1; 2; 3; 4])', msg, id);
asserts.checkerror('scatteredInterpolant([0 0 0; 1 0 0; 0 1 0; 0 0 -Inf], [1; 2; 3; 4])', msg, id);
%=============================================================================
% 'linear' extrapolation is the default of the 'linear' and 'natural' methods
asserts.isequal(scatteredInterpolant([0; 1; 0], [0; 0; 1], [1; 2; 3], 'natural').ExtrapolationMethod, 'linear');
asserts.isequal(scatteredInterpolant([0; 1; 0], [0; 0; 1], [1; 2; 3], 'nearest').ExtrapolationMethod, 'nearest');
% a single triangle extrapolates its plane, a plane is extrapolated exactly
F = scatteredInterpolant([0 0; 1 0; 0 1], [1; 2; 4]);
asserts.isapprox(F([2 2; -1 -1; 3 0; 0 3]), [9; -3; 4; 10], 1e-12);
P = [0 0; 2 0; 3 1; 2.5 3; 0.5 2.5; -0.5 1; 1 1; 1.5 2; 2 1.2];
Q = [4 1; 3 3; -1 3; -2 0; 1 -1; 3 -1; 1.5 4; 0 3.5; 5 5; -3 -3];
F = scatteredInterpolant(P, 1 + 2 * P(:, 1) - 3 * P(:, 2));
asserts.isapprox(F(Q), 1 + 2 * Q(:, 1) - 3 * Q(:, 2), 1e-12);
P3 = [0 0 0; 1 0 0; 0 1 0; 0 0 1; 1 1 1; 0.4 0.3 0.2];
Q3 = [2 0 0; 0 2 0; -1 -1 -1; 2 2 2; 0.5 0.5 -1];
F = scatteredInterpolant(P3, 1 - P3(:, 1) + 2 * P3(:, 2) + 3 * P3(:, 3));
asserts.isapprox(F(Q3), 1 - Q3(:, 1) + 2 * Q3(:, 2) + 3 * Q3(:, 3), 1e-12);
% outside the hull the value changes linearly with the distance from its nearest hull point,
% and matches the interpolated value on the hull
V = [1; -2; 4; 0.5; 3; 2; 1.5; -1; 6];
F = scatteredInterpolant(P, V);
edge = (P(2, :) + P(3, :)) / 2;
normal = [1, -1] / sqrt(2);
values = F(edge + [0; 0.5; 1; 1.5] * normal);
asserts.istrue(all(abs(diff(values, 2)) < 1e-12));
asserts.isapprox(values(1), (V(2) + V(3)) / 2, 1e-12);
corner = F(P(3, :) + [0; 1; 2] * [1, 0.2]);
asserts.istrue(abs(diff(corner, 2)) < 1e-12);
% the 'nearest' method extrapolates like 'linear' with 'linear' extrapolation
G = scatteredInterpolant(P, V, 'nearest', 'linear');
asserts.isapprox(G(Q), F(Q), 1e-12);
%=============================================================================
% the extrapolation method is 'linear', 'nearest' or 'none', in lowercase
msg = _('Extrapolation method must be ''linear'', ''nearest'' or ''none''.');
id = 'Nelson:scatteredInterpolant:invalidExtrapolationMethod';
asserts.checkerror('scatteredInterpolant([0; 1; 0], [0; 0; 1], [1; 2; 3], ''linear'', ''cubic'')', msg, id);
asserts.checkerror('scatteredInterpolant([0; 1; 0], [0; 0; 1], [1; 2; 3], ''linear'', ''LINEAR'')', msg, id);
F = scatteredInterpolant([0; 1; 0], [0; 0; 1], [1; 2; 3], 'linear', "none");
asserts.isequal(F.ExtrapolationMethod, 'none');
asserts.checkerror('scatteredInterpolant([0; 1; 0], [0; 0; 1], [1; 2; 3], ''linear'', '''')', msg, id);
% an assignment is checked the same way, and a rejected one leaves the property unchanged
F.ExtrapolationMethod = "nearest";
asserts.isequal(F.ExtrapolationMethod, 'nearest');
asserts.isequal(F(2, 2), 3);
F.ExtrapolationMethod = 'linear';
asserts.isapprox(F(2, 2), 7, 1e-12);
asserts.checkerror('F.ExtrapolationMethod = ''foo'';', msg, id);
asserts.checkerror('F.ExtrapolationMethod = ''Linear'';', msg, id);
asserts.checkerror('F.ExtrapolationMethod = '''';', msg, id);
asserts.checkerror('F.ExtrapolationMethod = [''n''; ''o''];', msg, id);
msg = _('Extrapolation method must be a character vector or a string scalar.');
id = 'Nelson:scatteredInterpolant:invalidExtrapolationType';
asserts.checkerror('F.ExtrapolationMethod = 1;', msg, id);
asserts.checkerror('F.ExtrapolationMethod = {''none''};', msg, id);
asserts.isequal(F.ExtrapolationMethod, 'linear');
%=============================================================================
% the method is 'linear', 'nearest' or 'natural', in lowercase, checked at construction and
% on assignment; assigning it keeps the extrapolation method
F = scatteredInterpolant([0; 1; 0], [0; 0; 1], [1; 2; 3], "natural");
asserts.isequal(F.Method, 'natural');
asserts.isequal(F.ExtrapolationMethod, 'linear');
asserts.isapprox(F(0.25, 0.25), 1.75, 1e-12);
F.Method = "nearest";
asserts.isequal(F.Method, 'nearest');
asserts.isequal(F.ExtrapolationMethod, 'linear');
msg = _('Interpolation method must be ''linear'', ''nearest'' or ''natural''.');
id = 'Nelson:scatteredInterpolant:invalidInterpolationMethod';
asserts.checkerror('scatteredInterpolant([0; 1; 0], [0; 0; 1], [1; 2; 3], ''cubic'')', msg, id);
asserts.checkerror('scatteredInterpolant([0; 1; 0], [0; 0; 1], [1; 2; 3], ''v4'')', msg, id);
asserts.checkerror('scatteredInterpolant([0; 1; 0], [0; 0; 1], [1; 2; 3], ''LINEAR'')', msg, id);
asserts.checkerror('scatteredInterpolant([0; 1; 0], [0; 0; 1], [1; 2; 3], '''', ''none'')', msg, id);
asserts.checkerror('F.Method = ''Natural'';', msg, id);
asserts.checkerror('F.Method = ''nat'';', msg, id);
msg = _('Interpolation method must be a character vector or a string scalar.');
asserts.checkerror('F.Method = 1;', msg, 'Nelson:scatteredInterpolant:invalidInterpolationType');
asserts.isequal(F.Method, 'nearest');
%=============================================================================
% 'natural' is Sibson natural neighbor interpolation (values from the reference)
P = [0 0; 1 0; 0 1; 1 1; 0.4 0.6];
V = (1:5)';
F = scatteredInterpolant(P, V, 'natural', 'none');
asserts.isapprox(F(0.3, 0.2), 2.4989911727616647, 1e-14);
asserts.isapprox(F([0.3 0.7], [0.9 0.2]), [3.7000000000000002, 2.7727916758910776], 1e-14);
% a query on the convex hull takes the linear value along the hull, a data point its value
asserts.isapprox(F(1 / 6, 0), 1.1666666666666665, 1e-14);
asserts.isapprox(F(1, 0.5), 3, 1e-14);
asserts.isequal(F(0.4, 0.6), 5);
asserts.isequal(F(1, 1), 4);
asserts.isequal(F(1.5, 0.5), NaN);
F = scatteredInterpolant(P, V + 1i * V .^ 2, 'natural');
asserts.isapprox(F(0.3, 0.2), 2.4989911727616647 + 9.492433795712488i, 1e-14);
%=============================================================================
% a grid of cospherical points, with flat simplices in its triangulation
[X, Y, Z] = meshgrid(linspace(0, 1, 3));
P = [X(:), Y(:), Z(:)];
V = P(:, 1) + 2 * P(:, 2) .^ 2 - P(:, 3) .* P(:, 1);
F = scatteredInterpolant(P, V, 'natural', 'none');
Q = [0.25 0.25 0.75; 0.5 0.25 0.25; 0.25 0.5 0.5; 0.75 0.5 0.25; 0.5 0.75 0.5; 0.75 0.75 0.75];
R = [0.3125; 0.625; 0.67871900826446308; 1.1339285714285716; 1.5000000000000002; 1.4375];
asserts.isapprox(F(Q), R, 1e-14);
%=============================================================================
% values that vary linearly are reproduced exactly, in two and three dimensions
P = [0 0; 1 0; 0 1; 1 1; 0.3 0.4; 0.7 0.2; 0.6 0.8; 0.2 0.9; 0.5 0.5];
F = scatteredInterpolant(P, 2 - 3 * P(:, 1) + 0.5 * P(:, 2), 'natural', 'none');
[XQ, YQ] = meshgrid(0.05:0.1:0.95);
asserts.isapprox(F(XQ, YQ), 2 - 3 * XQ + 0.5 * YQ, 1e-13);
P = [0 0 0; 1 0 0; 0 1 0; 0 0 1; 1 1 0; 1 0 1; 0 1 1; 1 1 1; 0.4 0.5 0.6; 0.2 0.7 0.3; 0.8 0.3 0.4];
F = scatteredInterpolant(P, 1 + P * [2; -1; 0.5], 'natural', 'none');
Q = [0.1 0.2 0.3; 0.5 0.5 0.5; 0.9 0.4 0.6; 0.3 0.8 0.7; 0.6 0.1 0.9];
asserts.isapprox(F(Q), 1 + Q * [2; -1; 0.5], 1e-13);
%=============================================================================
