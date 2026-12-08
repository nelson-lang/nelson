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
% Values the reference refuses: a log scale on datetime, categorical and polar
% rulers, horizontal bars in a polar histogram, and a bin limits mode while the
% bin counts are given by the user. The refused value leaves the object unchanged.
%=============================================================================
f = figure('Visible', 'off');
ax = axes(f);
plot(ax, datetime(2024, 1, 1:3), 1:3);
assert_checkerror('ax.XAxis.Scale = ''log'';', 'This ruler does not support a log scale.');
assert_isequal(ax.XAxis.Scale, 'linear');
% a numeric ruler keeps its log scale
ax.YAxis.Scale = 'log';
assert_isequal(ax.YAxis.Scale, 'log');
assert_isequal(ax.YScale, 'log');
%=============================================================================
clf(f);
ax = axes(f);
bar(ax, categorical({'a', 'b', 'c'}), 1:3);
assert_checkerror('ax.XAxis.Scale = ''log'';', 'This ruler does not support a log scale.');
assert_isequal(ax.XAxis.Scale, 'linear');
%=============================================================================
clf(f);
pax = polaraxes(f);
assert_checkerror('pax.RAxis.Scale = ''log'';', 'This ruler does not support a log scale.');
assert_isequal(pax.RAxis.Scale, 'linear');
assert_checkerror('pax.ThetaAxis.Scale = ''log'';', 'This ruler does not support a log scale.');
assert_isequal(pax.ThetaAxis.Scale, 'linear');
%=============================================================================
clf(f);
h = polarhistogram(randn(100, 1));
assert_checkerror('h.Orientation = ''horizontal'';', 'Horizontal bars are not supported in polar axes.');
assert_isequal(h.Orientation, 'vertical');
h.Orientation = 'vertical';
assert_isequal(h.Orientation, 'vertical');
% a cartesian histogram turns its bars
clf(f);
h = histogram(randn(100, 1));
h.Orientation = 'horizontal';
assert_isequal(h.Orientation, 'horizontal');
%=============================================================================
clf(f);
h = histogram('BinEdges', 0:3, 'BinCounts', [1 2 3]);
assert_isequal(h.BinCountsMode, 'manual');
assert_isequal(h.BinLimitsMode, 'manual');
msg = 'BinLimitsMode cannot be set while BinCountsMode is ''manual''.';
assert_checkerror('h.BinLimitsMode = ''auto'';', msg);
assert_isequal(h.BinLimitsMode, 'manual');
assert_checkerror('h.BinLimitsMode = ''manual'';', msg);
assert_isequal(h.BinCounts, [1 2 3]);
assert_isequal(h.BinEdges, 0:3);
% automatic bin counts accept both modes
clf(f);
h = histogram([1 2 2 3 3 3]);
h.BinLimitsMode = 'manual';
assert_isequal(h.BinLimitsMode, 'manual');
h.BinLimitsMode = 'auto';
assert_isequal(h.BinLimitsMode, 'auto');
close(f);
%=============================================================================
