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
% The limits and ticks of a datetime ruler read in the display format of the data
% when it shows a full date at the precision of the tick labels; otherwise in
% 'MMM dd, u', completed by the time of day the ticks call for. Ticks a year apart read in
% their label format. The automatic tick label format takes the format of the data
% when it shows the same fields without the year: a day and a month for day ticks,
% a time of day at the same precision for time ticks, a year for year ticks.
% Measured values.
%=============================================================================
t0 = datetime(2024, 3, 5);
% {data, data format, XLim format, XTick format, TickLabelFormat}
cases = { ...
  t0 + days(0:9), 'dd-MMM-uuuu', 'dd-MMM-uuuu', 'dd-MMM-uuuu', 'MMM dd'; ...
  t0 + days(0:9) + hours(10), 'dd-MMM-uuuu HH:mm:ss', 'MMM dd, u', 'MMM dd, u', 'MMM dd'; ...
  t0 + hours(0:9), 'dd-MMM-uuuu HH:mm:ss', 'MMM dd, u, HH:mm', 'MMM dd, u, HH:mm', 'HH:mm'; ...
  t0 + seconds(0:9), 'dd-MMM-uuuu HH:mm:ss', 'dd-MMM-uuuu HH:mm:ss', 'dd-MMM-uuuu HH:mm:ss', 'HH:mm:ss'; ...
  t0 + milliseconds(0:9), 'dd-MMM-uuuu HH:mm:ss', 'dd-MMM-uuuu HH:mm:ss', 'dd-MMM-uuuu HH:mm:ss', 'HH:mm:ss.SSSS'; ...
  t0 + calmonths(0:9), 'dd-MMM-uuuu', 'dd-MMM-uuuu', 'dd-MMM-uuuu', 'MMM'; ...
  t0 + calyears(0:9), 'dd-MMM-uuuu', 'dd-MMM-uuuu', 'u', 'u'; ...
  t0 + calyears(0:9), 'uuuu', 'MMM dd, u', 'uuuu', 'uuuu'; ...
  t0 + days(0:9), 'yyyy/MM/dd', 'yyyy/MM/dd', 'yyyy/MM/dd', 'MMM dd'; ...
  t0 + days(0:9), 'eee dd-MMM-yyyy', 'eee dd-MMM-yyyy', 'eee dd-MMM-yyyy', 'MMM dd'; ...
  t0 + days(0:9), 'dd', 'MMM dd, u', 'MMM dd, u', 'MMM dd'; ...
  t0 + days(0:9), 'dd-MMM', 'MMM dd, u', 'MMM dd, u', 'dd-MMM'; ...
  t0 + days(0:9), 'dd/MM', 'MMM dd, u', 'MMM dd, u', 'dd/MM'; ...
  t0 + days(0:9), 'MMM-uuuu', 'MMM dd, u', 'MMM dd, u', 'MMM dd'; ...
  t0 + hours(0:9), 'HH:mm', 'MMM dd, u, HH:mm', 'MMM dd, u, HH:mm', 'HH:mm'; ...
  t0 + hours(0:9), 'yyyy-MM-dd HH:mm', 'yyyy-MM-dd HH:mm', 'yyyy-MM-dd HH:mm', 'HH:mm'; ...
  t0 + hours(0:9), 'yyyy-MM-dd HH', 'MMM dd, u, HH:mm', 'MMM dd, u, HH:mm', 'HH:mm'; ...
  t0 + hours(0:9), 'yyyy-MM-dd HH:mm:ss', 'MMM dd, u, HH:mm', 'MMM dd, u, HH:mm', 'HH:mm'; ...
  t0 + seconds(0:9), 'HH:mm', 'MMM dd, u, HH:mm:ss', 'MMM dd, u, HH:mm:ss', 'HH:mm:ss'; ...
  t0 + seconds(0:9), 'yyyy-MM-dd HH:mm:ss.SSS', 'yyyy-MM-dd HH:mm:ss.SSS', 'yyyy-MM-dd HH:mm:ss.SSS', 'HH:mm:ss'; ...
  t0 + seconds(0:9), 'hh:mm:ss a', 'MMM dd, u, HH:mm:ss', 'MMM dd, u, HH:mm:ss', 'hh:mm:ss a'; ...
  t0 + milliseconds(0:9), 'HH:mm:ss', 'MMM dd, u, HH:mm:ss.SSS', 'MMM dd, u, HH:mm:ss.SSSS', 'HH:mm:ss'; ...
  t0 + minutes(0:9), 'HH:mm:ss', 'MMM dd, u, HH:mm', 'MMM dd, u, HH:mm', 'HH:mm'; ...
  t0 + hours(0:4:48), 'dd-MMM-uuuu HH:mm:ss', 'MMM dd, u, HH:mm', 'MMM dd, u, HH:mm', 'MMM dd, HH:mm'};
for k = 1:size(cases, 1)
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  ax = axes(f);
  t = cases{k, 1};
  t.Format = cases{k, 2};
  plot(ax, t, 1:numel(t));
  drawnow();
  assert_isequal(ax.XAxis.TickLabelFormat, cases{k, 5});
  assert_isequal(ax.XLim.Format, cases{k, 3});
  assert_isequal(ax.XTick.Format, cases{k, 4});
  assert_isequal(ax.XAxis.Limits.Format, cases{k, 3});
  assert_isequal(ax.XAxis.TickValues.Format, cases{k, 4});
  close(f);
end
%=============================================================================
% the limits show at most milliseconds
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
t = t0 + milliseconds(0:9);
t.Format = 'HH:mm';
plot(ax, t, 1:10);
drawnow();
assert_isequal(ax.XLim.Format, 'MMM dd, u, HH:mm:ss.SSS');
assert_isequal(ax.XTick.Format, 'MMM dd, u, HH:mm:ss.SSSS');
close(f);
%=============================================================================
% the data keep their own format
f = figure('Visible', 'off');
ax = axes(f);
t = t0 + hours(0:9);
t.Format = 'HH:mm';
h = plot(ax, t, 1:10);
assert_isequal(h.XData.Format, 'HH:mm');
close(f);
%=============================================================================
