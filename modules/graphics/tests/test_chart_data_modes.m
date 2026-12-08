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
% Data modes of polarscatter, bubblechart and violinplot.
%=============================================================================
f = figure('Visible', 'off');
pa = polaraxes(f);
p = polarscatter(pa, 0:0.1:1, 1:11);
assert_isequal(p.CDataMode, 'auto');
f2 = figure('Visible', 'off');
pa2 = polaraxes(f2);
p2 = polarscatter(pa2, 0:0.1:1, 1:11, 20, 'r');
assert_isequal(p2.CDataMode, 'manual');
f3 = figure('Visible', 'off');
pa3 = polaraxes(f3);
p3 = polarscatter(pa3, 0:0.1:1, 1:11, 20, 1:11);
assert_isequal(p3.CDataMode, 'manual');
%=============================================================================
ax = axes(figure('Visible', 'off'));
b = bubblechart(ax, 1:3, 1:3, 1:3);
assert_isequal(b.SizeDataMode, 'manual');
assert_isequal(b.CDataMode, 'auto');
s = scatter(axes(figure('Visible', 'off')), 1:3, 1:3);
assert_isequal(s.SizeDataMode, 'auto');
%=============================================================================
ax = axes(figure('Visible', 'off'));
v = violinplot(ax, randn(20, 3));
assert_isequal(v(1).XDataMode, 'auto');
assert_isequal(unique(double(v(2).XData)), 2);
v(1).XData = 5 * ones(20, 1);
assert_isequal(v(1).XDataMode, 'manual');
assert_isequal(v(2).XDataMode, 'auto');
w = violinplot(axes(figure('Visible', 'off')), [1 1 2 2 3 3]', randn(6, 1));
assert_isequal(w.XDataMode, 'manual');
close all
%=============================================================================
