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
close all
%=============================================================================
% data, limits and ticks of a datetime ruler read back as datetime values
f = figure('Visible', 'off');
ax = axes(f);
t = datetime(2024, 1, 1) + days(0:4);
h = plot(ax, t, 1:5);
drawnow();
assert_isequal(class(h.XData), 'datetime');
assert_isequal(class(ax.XLim), 'datetime');
assert_isequal(class(ax.XTick), 'datetime');
assert_isequal(class(ax.XAxis.Limits), 'datetime');
assert_isequal(class(ax.XAxis.TickValues), 'datetime');
assert_isapprox(datenum(h.XData), datenum(t), 1e-9);
% indexing a typed property
assert_isequal(class(h.XData(1:2)), 'datetime');
assert_isapprox(datenum(h.XData(1:2)), datenum(t(1:2)), 1e-9);
assert_isequal(size(h.XData(:)'), [1 5]);
% the y data stay numbers
assert_isequal(class(h.YData), 'double');
% numbers are no limits of a datetime ruler
errored = false;
try
  ax.XLim = [1 2];
catch
  errored = true;
end
assert_istrue(errored);
ax.XLim = [datetime(2024, 1, 2) datetime(2024, 1, 4)];
assert_isequal(ax.XLim, [datetime(2024, 1, 2) datetime(2024, 1, 4)]);
% numbers given as data read back as numbers
h.XData = datenum(t);
assert_isequal(class(h.XData), 'double');
h.XData = t;
assert_isequal(class(h.XData), 'datetime');
close(f);
%=============================================================================
% a duration given in another unit than the ruler shows is kept as given
f = figure('Visible', 'off');
ax = axes(f);
h = plot(ax, hours(1:3), 1:3);
assert_isequal(class(h.XData), 'duration');
assert_isequal(h.XData, hours(1:3));
h.XData = minutes([60 120 180]);
assert_isequal(h.XData, minutes([60 120 180]));
assert_isequal(class(ax.XLim), 'duration');
close(f);
%=============================================================================
% categorical bars: the data keep their order, the end points stay numbers
f = figure('Visible', 'off');
ax = axes(f);
X = categorical({'c', 'b', 'a'});
b = bar(ax, X, [3 2 1]);
assert_isequal(class(b.XData), 'categorical');
assert_isequal(cellstr(b.XData), {'c', 'b', 'a'});
assert_isequal(b.YData, [3 2 1]);
assert_isequal(class(b.XEndPoints), 'double');
assert_isequal(class(ax.XTick), 'categorical');
close(f);
%=============================================================================
% horizontal bars of dates: the dates lie along y
f = figure('Visible', 'off');
ax = axes(f);
t = datetime(2024, 1, 1) + days(0:2);
b = barh(ax, t, [1 2 3]);
assert_isequal(class(b.XData), 'datetime');
assert_isequal(class(b.XEndPoints), 'datetime');
assert_isequal(class(b.YEndPoints), 'double');
assert_isequal(class(ax.YLim), 'datetime');
close(f);
%=============================================================================
% other charts take dates and durations
f = figure('Visible', 'off');
t = datetime(2024, 1, 1) + days(0:3);
ax = axes(f);
h = stem(ax, t, 1:4);
assert_isequal(class(h.XData), 'datetime');
cla(ax);
h = scatter(ax, t, 1:4);
assert_isequal(class(h.XData), 'datetime');
cla(ax);
h = errorbar(ax, t, 1:4, 0.1 * ones(1, 4));
assert_isequal(class(h.XData), 'datetime');
cla(ax);
h = plot3(ax, t, 1:4, 1:4);
assert_isequal(class(h.XData), 'datetime');
cla(ax);
h = stairs(ax, hours(0:3), 1:4);
assert_isequal(class(h.XData), 'duration');
close(f);
%=============================================================================
% a stacked plot of dates or durations shows them on its shared x-axis
f = figure('Visible', 'off');
d = datetime(2024, 1, 1) + caldays(0:9);
s = stackedplot(f, d', [(1:10)' (10:-1:1)']);
assert_isequal(class(s.XData), 'datetime');
assert_isequal(class(s.XLimits), 'datetime');
assert_isequal(s.XLimits, [datetime(2024, 1, 1) datetime(2024, 1, 10)]);
s.XLimits = [datetime(2024, 1, 2) datetime(2024, 1, 5)];
assert_isequal(s.XLimits, [datetime(2024, 1, 2) datetime(2024, 1, 5)]);
errored = false;
try
  s.XLimits = [2 5];
catch
  errored = true;
end
assert_istrue(errored);
close(f);
f = figure('Visible', 'off');
du = hours(0:9);
du.Format = 'hh:mm:ss';
s = stackedplot(f, du', (1:10)');
assert_isequal(class(s.XData), 'duration');
assert_isequal(s.XData.Format, 'hh:mm:ss');
assert_isequal(s.XLimits, [hours(0) hours(9)]);
close(f);
%=============================================================================
% dates are binned on whole days, centred on the data
f = figure('Visible', 'off');
d = datetime(2024, 1, 1) + days([0 0.5 1 3 3.2 7 9 9.5]);
h = histogram(d);
assert_isequal(class(h.Data), 'datetime');
assert_isequal(h.BinEdges, datetime(2024, 1, [1 6 11]));
assert_isequal(h.Values, [5 3]);
assert_isequal(h.BinWidth, hours(120));
assert_isequal(h.BinLimits, datetime(2024, 1, [1 11]));
assert_isequal(h.BinMethod, 'auto');
ax = gca;
assert_isequal(ax.XLim, [datetime(2023, 12, 31, 12, 0, 0) datetime(2024, 1, 11, 12, 0, 0)]);
% a bin count keeps whole days
h = histogram(d, 4);
assert_isequal(h.BinEdges, datetime(2023, 12, 31) + days(0:3:12));
assert_isequal(h.Values, [3 2 1 2]);
assert_isequal(h.BinMethod, 'manual');
% a bin width as a duration
h = histogram(d, 'BinWidth', days(2));
assert_isequal(h.BinEdges, datetime(2024, 1, 1) + days(0:2:10));
assert_isequal(h.Values, [3 2 0 1 2]);
close(f);
%=============================================================================
% durations are binned on whole units of their format
f = figure('Visible', 'off');
h = histogram(hours([1 2 2 3 7.5]));
assert_isequal(h.BinEdges, hours([0 4 8]));
assert_isequal(h.Values, [4 1]);
assert_isequal(h.BinWidth, hours(4));
ax = gca;
assert_isapprox(hours(ax.XLim), [-0.4 8.4], 1e-9);
h = histogram(minutes([1 2 2 3 75]));
assert_isequal(h.BinEdges, minutes([1 38 75]));
assert_isequal(h.BinWidth, minutes(37));
close(f);
%=============================================================================
% day ticks count from the day the data start in
f = figure('Visible', 'off', 'Position', [100 100 1120 420]);
ax = subplot(1, 3, 1, 'Parent', f);
plot(ax, datetime(2024, 1, 1) + days(0:30), 1:31);
xlim(ax, [datetime(2024, 1, 2, 12, 0, 0) datetime(2024, 1, 27, 12, 0, 0)]);
drawnow();
assert_isequal(ax.XTick, datetime(2024, 1, [7 13 19 25]));
xlim(ax, [datetime(2024, 2, 20) datetime(2024, 3, 25)]);
drawnow();
assert_isequal(ax.XTick, datetime(2024, [2 3 3], [26 11 25]));
% a histogram counts from its first value, its labels carry the year across one
cla(ax);
d = datetime(2024, 1, 1) + days([0 0.5 1 3 3.2 7 9 9.5 12 15 15.5 20]);
histogram(ax, d);
drawnow();
assert_isequal(ax.XTick, datetime(2024, 1, [1 8 15 22]));
assert_isequal(ax.XTickLabel, {'Jan 01, 2024'; ''; 'Jan 15, 2024'; ''});
%=============================================================================
% violins of data columns: positions are the categories '1', '2', ... stored as rows;
% a horizontal violin puts them on the y-axis
cla(ax);
v = violinplot(ax, [1 2 2 3 4]);
assert_isequal(class(v.XData), 'categorical');
assert_isequal(cellstr(v.XData), repmat({'1'}, 1, 5));
assert_isequal(v.YData, [1 2 2 3 4]);
cla(ax);
v = violinplot(ax, [1 2 3; 4 5 6], 'Orientation', 'horizontal');
assert_isequal(cellstr(v(2).XData), {'2', '2'});
assert_isequal(v(1).YData, [1 4]);
assert_isequal(class(ax.YLim), 'categorical');
% numeric violins held on a categorical ruler keep numeric positions and the limits
cla(ax);
violinplot(ax, [1 2 2 3 4]);
hold(ax, 'on');
v = violinplot(ax, [1 1 1 2 2 2], [1 2 2 3 4 5]);
hold(ax, 'off');
assert_isequal(v.XData, [1 1 1 2 2 2]);
assert_isequal(cellstr(ax.XLim), {'1', '1'});
close(f);
%=============================================================================
