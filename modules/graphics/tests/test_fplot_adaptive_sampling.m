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
f = figure('Visible', 'off');
ax = axes(f);
% straight lines: MeshDensity points plus one point inside each interval
h = fplot(ax, @(x) x);
asserts.isequal(numel(h.XData), 45);
asserts.isapprox(h.XData([1 3 45]), [-5, -5 + 10 / 22, 5], 1e-12);
middle = (h.XData(2) - h.XData(1)) / (10 / 22);
asserts.istrue(middle > 0.3 && middle < 0.7);
asserts.isfalse(abs(middle - 0.5) < 1e-6);
h = fplot(ax, @(x) x .^ 3);
asserts.isequal(numel(h.XData), 45);
%=============================================================================
% curved parts get more points, values reach the extrema
h = fplot(ax, @(x) x .^ 2);
asserts.istrue(numel(h.XData) > 45 && numel(h.XData) < 70);
asserts.istrue(all(diff(h.XData) > 0));
h = fplot(ax, @(x) sin(2 * x));
asserts.istrue(numel(h.XData) > 250);
asserts.isapprox(min(h.YData), -1, 1e-5);
asserts.isapprox(max(h.YData), 1, 1e-5);
asserts.isapprox(h.YData, sin(2 * h.XData), 1e-12);
asserts.isequal(h.XData([1 end]), [-5 5]);
%=============================================================================
% a corner is refined on both sides
h = fplot(ax, @(x) abs(x));
asserts.istrue(numel(h.XData) > 55);
asserts.istrue(min(abs(h.XData(h.XData ~= 0))) < 1e-2);
%=============================================================================
% a denser mesh needs no refinement for a smooth curve
h = fplot(ax, @(x) sin(x), [0 pi], 'MeshDensity', 47);
asserts.istrue(numel(h.XData) >= 93 && numel(h.XData) < 110);
close(f);
%=============================================================================
