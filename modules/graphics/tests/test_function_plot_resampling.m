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
% A function plot samples its function again when its range or density changes,
% and its axes keep automatic tight limits that follow the range.
f = figure('Visible', 'off');
ax = axes(f);
h = fplot(ax, @sin);
asserts.isequal(char(ax.XLimMode), 'auto');
asserts.isequal(char(ax.XLimitMethod), 'tight');
asserts.isequal(char(ax.YLimitMethod), 'tight');
asserts.isequal(ax.XLim, [-5 5]);
n = numel(h.XData);
h.MeshDensity = 47;
asserts.istrue(numel(h.XData) > n);
h.XRange = [-5 15];
asserts.isequal(char(h.XRangeMode), 'manual');
asserts.isequal(h.XData(end), 15);
asserts.isapprox(h.YData, sin(h.XData), 1e-12);
drawnow();
asserts.isequal(ax.XLim, [-5 15]);
%=============================================================================
cla(ax);
h = fplot(ax, @sin, @cos);
h.TRange = [0 3];
asserts.isequal(char(h.TRangeMode), 'manual');
asserts.isapprox(h.XData(1), 0, 1e-12);
asserts.isapprox(h.YData(end), cos(3), 1e-12);
n = numel(h.XData);
h.MeshDensity = 31;
asserts.istrue(numel(h.XData) >= n);
%=============================================================================
cla(ax);
h = fsurf(ax, @(x, y) x.^2 + y.^2);
h.XRange = [-5 15];
asserts.isequal(h.XData(1, end), 15);
asserts.isequal(h.CData(:)', h.ZData);
drawnow();
asserts.isequal(ax.XLim, [-5 15]);
h.MeshDensity = 9;
asserts.isequal(size(h.CData), [9 9]);
%=============================================================================
cla(ax);
h = fcontour(ax, @(x, y) x.^2 + y.^2);
h.LevelStep = 11;
asserts.isequal(h.LevelList, [11 22 33 44]);
drawnow();
asserts.isequal(ax.CLim, [11 44]);
delete(f);
%=============================================================================
