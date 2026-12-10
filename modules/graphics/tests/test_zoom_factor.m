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
% zoom(factor) scales the limits about their centre: x and y in 2-D
f = figure('Visible', 'off');
ax = axes(f);
plot(ax, 1:10);
set(ax, 'XLim', [0 10], 'YLim', [0 10], 'ZLim', [-1 1]);
zoom(ax, 2);
assert_isapprox(ax.XLim, [2.5 7.5], 1e-12);
assert_isapprox(ax.YLim, [2.5 7.5], 1e-12);
assert_isequal(ax.ZLim, [-1 1]);
% below 1 it zooms out, no further than the view of the first zoom and the data
set(ax, 'XLim', [0 10]);
zoom(ax, 0.5);
assert_isapprox(ax.XLim, [0 10], 1e-12);
assert_isapprox(ax.YLim, [0 10], 1e-12);
% automatic limits become manual
set(ax, 'XLimMode', 'auto', 'YLimMode', 'auto');
zoom(ax, 2);
assert_isequal(ax.XLimMode, 'manual');
assert_isequal(ax.YLimMode, 'manual');
% a logarithmic axis zooms about its logarithmic centre
set(ax, 'XScale', 'log', 'XLim', [1 100]);
zoom(ax, 2);
assert_isapprox(ax.XLim, [10 ^ 0.5, 10 ^ 1.5], 1e-12);
set(ax, 'XScale', 'linear');
% a reversed axis keeps its centre
set(ax, 'XDir', 'reverse', 'XLim', [0 10]);
zoom(ax, 2);
assert_isapprox(ax.XLim, [2.5 7.5], 1e-12);
set(ax, 'XDir', 'normal');
% the zoom Motion applies, even with the mode off
zoom(f, 'xon');
zoom(f, 'off');
set(ax, 'XLim', [0 10], 'YLim', [0 10]);
zoom(ax, 2);
assert_isapprox(ax.XLim, [2.5 7.5], 1e-12);
assert_isequal(ax.YLim, [0 10]);
set(zoom(f), 'Motion', 'both');
% it works after zoom off
zoom(ax, 'off');
set(ax, 'XLim', [0 10]);
zoom(ax, 2);
assert_isapprox(ax.XLim, [2.5 7.5], 1e-12);
% a factor that is not a positive finite number has no effect
set(ax, 'XLim', [0 10]);
lastwarn('');
zoom(ax, 0);
assert_isequal(lastwarn(), _('Zoom factor must be a positive finite number: the zoom had no effect.'));
assert_isequal(ax.XLim, [0 10]);
close(f);
%=============================================================================
% a 3-D view zooms its z limits too
f = figure('Visible', 'off');
ax = axes(f);
surf(ax, peaks(10));
set(ax, 'XLim', [0 10], 'YLim', [0 10], 'ZLim', [-10 10]);
zoom(ax, 2);
assert_isapprox(ax.XLim, [2.5 7.5], 1e-12);
assert_isapprox(ax.ZLim, [-5 5], 1e-12);
close(f);
%=============================================================================
% zoom out returns to the view before the first zoom, modes included
f = figure('Visible', 'off');
ax = axes(f);
plot(ax, 1:10);
drawnow();
initial = ax.XLim;
zoom(ax, 2);
zoom(ax, 2);
zoom(ax, 'out');
assert_isequal(ax.XLim, initial);
assert_isequal(ax.XLimMode, 'auto');
% zoom reset makes the current view the one zoom out returns to
xlim(ax, [2 4]);
zoom(ax, 'reset');
xlim(ax, [3 3.5]);
zoom(ax, 'out');
assert_isequal(ax.XLim, [2 4]);
close(f);
%=============================================================================
% a polar axes keeps its range
f = figure('Visible', 'off');
pax = polaraxes(f);
polarplot(pax, 1:10);
range = pax.RLim;
zoom(pax, 2);
assert_isequal(pax.RLim, range);
close(f);
%=============================================================================
% zoom out: from the view of the first zoom, an automatic limit already shows the data and
% nothing changes; a view within the first view and the data stops at them, end by end;
% a view out of them zooms out freely
f = figure('Visible', 'off', 'Position', [338 144 859 517]);
ax = axes(f);
plot(ax, 0:10, 0:10);
drawnow();
zoom(ax, 0.5);
assert_isequal([ax.XLim ax.YLim], [0 10 0 10]);
assert_isequal({ax.XLimMode, ax.YLimMode}, {'auto', 'auto'});
zoom(ax, 2);
zoom(ax, 0.25);
assert_isequal([ax.XLim ax.YLim], [0 10 0 10]);
zoom(ax, 2);
ax.XLim = [4 6];
zoom(ax, 0.25);
assert_isapprox([ax.XLim ax.YLim], [1 9 0 10], 1e-12);
zoom(ax, 'out');
zoom(ax, 2);
ax.XLim = [-20 30];
zoom(ax, 0.5);
assert_isapprox([ax.XLim ax.YLim], [-45 55 0 10], 1e-12);
clf(f);
ax = axes(f);
plot(ax, 0:10, 0:10);
ax.XLim = [2 30];
drawnow();
zoom(ax, 0.5);
assert_isequal([ax.XLim ax.YLim], [2 30 2 10]);
assert_isequal({ax.XLimMode, ax.YLimMode}, {'manual', 'auto'});
ax.YLim = [2 8];
zoom(ax, 0.5);
assert_isequal([ax.XLim ax.YLim], [0 30 0 10]);
clf(f);
ax = axes(f);
surf(ax, peaks(10));
drawnow();
zoom(ax, 2);
zoom(ax, 0.25);
assert_isequal([ax.XLim ax.YLim ax.ZLim], [0 10 0 10 -8 8]);
close(f);
%=============================================================================
