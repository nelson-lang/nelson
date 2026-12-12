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
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f);
%=============================================================================
% bar: CData repeats a color FaceColor, 'flat' edges take one CData row per bar
h = bar(ax, 1:3);
assert_isequal(size(h.CData), [3 3]);
assert_isapprox(h.CData, repmat([0.066 0.443 0.745], 3, 1), 1e-12);
assert_isequal(h.CDataMode, 'auto');
h.FaceColor = [1 0 0];
assert_isequal(h.CData, repmat([1 0 0], 3, 1));
h.FaceColor = [0.066 0.443 0.745];
h.EdgeColor = 'flat';
h.CData(2, :) = [1 0 1];
assert_isequal(h.CDataMode, 'manual');
d = nelson.graphics.internal.webDisplayList(f);
assert_istrue(contains(d, 'rgba(255,0,255,1.000000)'));
assert_isapprox(h.FaceColor, [0.066 0.443 0.745], 1e-12);
cla(ax);
h = bar(ax, 1:3);
h.CData = [1 2 3]';
h.EdgeColor = 'flat';
drawnow();
assert_isequal(ax.CLim, [1 3]);
cla(ax);
%=============================================================================
% constantline: the line is drawn with its Alpha
h = xline(ax, 0.5);
assert_istrue(~isempty(regexp(nelson.graphics.internal.webDisplayList(f), 'rgba\(3[23],3[23],3[23],0\.700000\)', ...
  'once')));
h.Alpha = 0.3;
assert_istrue(~isempty(regexp(nelson.graphics.internal.webDisplayList(f), 'rgba\(3[23],3[23],3[23],0\.300000\)', ...
  'once')));
cla(ax);
%=============================================================================
% contour: a label color shows the labels
[cm, h] = contour(ax, peaks(10));
assert_isequal(char(h.ShowText), 'off');
h.LabelColor = 'flat';
assert_isequal(char(h.ShowText), 'on');
h.ShowText = 'off';
assert_isequal(char(h.ShowText), 'off');
cla(ax);
[cm, h] = contour(ax, peaks(10), 'LabelColor', 'r');
assert_isequal(char(h.ShowText), 'on');
cla(ax);
%=============================================================================
% histogram2: empty bins and automatic edges change the drawing
h = histogram2(ax, [0 0 1 3], [0 0 1 3]);
d1 = nelson.graphics.internal.webDisplayList(f);
h.ShowEmptyBins = 'on';
d2 = nelson.graphics.internal.webDisplayList(f);
assert_isfalse(isequal(d1, d2));
h.EdgeColor = 'auto';
d3 = nelson.graphics.internal.webDisplayList(f);
assert_isfalse(isequal(d2, d3));
cla(ax);
%=============================================================================
% quiver: Clipping 'on' cuts the arrows at the limits, 'off' draws them whole
h = quiver(ax, 1:3, 1:3, 1:3, 1:3);
xlim(ax, [1 3]);
ylim(ax, [1 3]);
on = numel(strfind(nelson.graphics.internal.webDisplayList(f), '"kind":"line"'));
h.Clipping = 'off';
off = numel(strfind(nelson.graphics.internal.webDisplayList(f), '"kind":"line"'));
assert_istrue(off > on);
cla(ax);
%=============================================================================
% text: AffectAutoLimits 'on' puts its position in the automatic limits
delete(ax);
ax = axes(f);
h = text(ax, 2, 3, 'hi');
hold(ax, 'on');
plot(ax, 0:1, 0:1);
drawnow();
assert_isequal([ax.XLim, ax.YLim], [0 1 0 1]);
h.AffectAutoLimits = 'on';
drawnow();
assert_isequal([ax.XLim, ax.YLim], [0 2 0 3]);
h.Position = [4 5 0];
drawnow();
assert_isequal([ax.XLim, ax.YLim], [0 4 0 5]);
h.AffectAutoLimits = 'off';
drawnow();
assert_isequal([ax.XLim, ax.YLim], [0 1 0 1]);
delete(f);
%=============================================================================
