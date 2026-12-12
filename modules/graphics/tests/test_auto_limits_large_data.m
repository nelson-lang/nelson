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
% automatic limits of large data: only finite values count, and 0 is not added
f = figure('Visible', 'off');
ax = axes(f);
y = 5 + rand(1, 200000);
y([10 20 30]) = [NaN Inf -Inf];
h = line(ax, 1:numel(y), y);
yl = ax.YLim;
assert_istrue(yl(1) >= 4 && yl(1) <= 5);
assert_istrue(yl(2) >= 6 && yl(2) <= 7);
xl = ax.XLim;
asserts.isequal(xl, [0 numel(y)]);
%=============================================================================
% the limits follow the data set afterwards
h.YData = y + 10;
yl = ax.YLim;
assert_istrue(yl(1) >= 14 && yl(1) <= 15);
%=============================================================================
% X in auto mode follows the number of points
h2 = plot(ax, 1:5);
asserts.isequal(h2.XData, 1:5);
h2.YData = 1:7;
asserts.isequal(h2.XData, 1:7);
h2.Color = 'r';
asserts.isequal(h2.XData, 1:7);
asserts.isequal(h2.ZData, zeros(1, 0));
h3 = line(ax, 1:3, 1:3, [2 3 4]);
h3.YData = [3 2 1];
asserts.isequal(h3.ZData, [2 3 4]);
%=============================================================================
% large images and colour data: limits and colour limits from the finite values
cla(ax);
c = 100 + rand(1500);
c(1) = NaN;
im = imagesc(ax, c);
cl = ax.CLim;
assert_istrue(cl(1) >= 100 && cl(1) < 100.01);
assert_istrue(cl(2) <= 101 && cl(2) > 100.99);
im.CData = -c;
cl = ax.CLim;
assert_istrue(cl(1) >= -101 && cl(1) < -100.99);
%=============================================================================
% only non-finite values: limits stay usable
cla(ax);
line(ax, 1:3, [NaN Inf -Inf]);
yl = ax.YLim;
asserts.isequal(numel(yl), 2);
assert_istrue(all(isfinite(yl)));
close(f);
%=============================================================================
