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
h = fsurf(@(u, v) u, @(u, v) v, @(u, v) u + v);
asserts.isequal(h.Type, 'parameterizedfunctionsurface');
asserts.istrue(isgraphics(h, 'parameterizedfunctionsurface'));
asserts.isequal(h.URange, [-5 5]);
asserts.isequal(h.VRange, [-5 5]);
asserts.isequal(h.URangeMode, 'auto');
asserts.isequal(h.VRangeMode, 'auto');
asserts.isequal(h.MeshDensity, 35);
asserts.isequal(h.ShowContours, 'off');
asserts.isequal(h.FaceColor, 'interp');
asserts.isequal(h.EdgeColor, [0 0 0]);
asserts.isequal(func2str(h.ZFunction), '@(u,v)u+v');
asserts.isequal(size(h.XData), [1 1225]);
asserts.isequal(size(h.ZData), [1 1225]);
asserts.isequal(h.XData(1:3), [-5 -5 -5]);
asserts.isapprox(h.YData(1:3), [-5, -5 + 10 / 34, -5 + 20 / 34], 1e-6);
asserts.isapprox(h.ZData, h.XData + h.YData, 1e-6);
ax = gca();
asserts.isequal(ax.View, [-37.5 30]);
asserts.isequal(ax.XLim, [-5 5]);
asserts.isequal(ax.ZLim, [-10 10]);
close(f);
%=============================================================================
f = figure('Visible', 'off');
h = fsurf(@(u, v) u, @(u, v) v, @(u, v) u + v, 'MeshDensity', 5);
asserts.isequal(h.XData, [-5 -5 -5 -5 -5 -2.5 -2.5 -2.5 -2.5 -2.5 0 0 0 0 0 2.5 2.5 2.5 2.5 2.5 5 5 5 5 5]);
asserts.isequal(h.YData, repmat([-5 -2.5 0 2.5 5], 1, 5));
h.URange = [0 2];
asserts.isequal(h.URangeMode, 'manual');
asserts.isequal(h.VRangeMode, 'auto');
asserts.isequal(h.XData([1 end]), [0 2]);
h.MeshDensity = 10;
asserts.isequal(size(h.XData), [1 100]);
h.ZFunction = @(u, v) u .* v;
asserts.isapprox(h.ZData, h.XData .* h.YData, 1e-6);
close(f);
%=============================================================================
f = figure('Visible', 'off');
h = fsurf(@(u, v) u, @(u, v) v, @(u, v) u .* v, [0 1 0 2]);
asserts.isequal(h.URange, [0 1]);
asserts.isequal(h.VRange, [0 2]);
asserts.isequal(h.URangeMode, 'manual');
h = fsurf(@(u, v) u, @(u, v) v, @(u, v) u + v, [0 1]);
asserts.isequal(h.URange, [0 1]);
asserts.isequal(h.VRange, [0 1]);
close(f);
%=============================================================================
f = figure('Visible', 'off');
h = fsurf(@(u, v) u .* cos(v), @(u, v) u .* sin(v), @(u, v) v);
asserts.isequal(h.DisplayName, '{u} {cos}({v}),{u} {sin}({v}),{v}');
asserts.isapprox(h.XData(1:3), [-5 * cos(-5), -5 * cos(-5 + 10 / 34), -5 * cos(-5 + 20 / 34)], 1e-4);
close(f);
%=============================================================================
f = figure('Visible', 'off');
h = fmesh(@(u, v) u, @(u, v) v, @(u, v) u .* v);
asserts.isequal(h.Type, 'parameterizedfunctionsurface');
asserts.isequal(h.FaceColor, [1 1 1]);
asserts.isequal(h.EdgeColor, 'interp');
close(f);
%=============================================================================
f = figure('Visible', 'off');
h = fsurf(@(u, v) u, @(u, v) v, @(u, v) u + v);
asserts.isfalse(isprop(h, 'XRange'));
asserts.istrue(isprop(h, 'XFunction'));
asserts.istrue(isprop(h, 'VRangeMode'));
close(f);
%=============================================================================
