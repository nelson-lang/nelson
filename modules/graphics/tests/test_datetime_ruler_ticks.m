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
% A datetime ruler picks a calendar step from the span of the data, shows every
% other tick when the labels along x would overlap, and its automatic limits
% reach out to the ticks around the data. Expected values come from the
% reference with a default figure.
%=============================================================================
% start, span in days, axis, ticks, format, secondary format, first and last
% labels, limits
cases = {
  {'2020-01-01', 2.893518519e-05, 'x', 6, 'HH:mm:ss.SSS', 'MMM dd, u', '00:00:00.000', '00:00:02.500', '2020-01-01 00:00:00', '2020-01-01 00:00:02'}
  {'2020-01-01', 8.101851852e-05, 'x', 8, 'HH:mm:ss', 'MMM dd, u', '00:00:00', '00:00:07', '2020-01-01 00:00:00', '2020-01-01 00:00:07'}
  {'2020-01-01', 0.0002662037037, 'x', 7, 'HH:mm:ss', 'MMM dd, u', '00:00:00', '00:00:24', '2020-01-01 00:00:00', '2020-01-01 00:00:24'}
  {'2020-01-01', 0.001157407407, 'x', 8, 'HH:mm:ss', 'MMM dd, u', '00:00:00', '00:01:45', '2020-01-01 00:00:00', '2020-01-01 00:01:45'}
  {'2020-01-01', 0.01736111111, 'x', 14, 'HH:mm', 'MMM dd, u', '00:00', '00:26', '2020-01-01 00:00:00', '2020-01-01 00:26:00'}
  {'2020-01-01', 1.145833333, 'x', 6, 'MMM dd, HH:mm', 'u', 'Jan 01, 00:00', 'Jan 02, 06:00', '2020-01-01 00:00:00', '2020-01-02 06:00:00'}
  {'2020-01-01', 5, 'x', 6, 'MMM dd', 'u', 'Jan 01', 'Jan 06', '2020-01-01 00:00:00', '2020-01-06 00:00:00'}
  {'2020-01-01', 8.2, 'x', 10, 'MMM dd', 'u', 'Jan 01', 'Jan 10', '2020-01-01 00:00:00', '2020-01-10 00:00:00'}
  {'2020-01-01', 28, 'x', 11, 'MMM dd', 'u', 'Jan 01', 'Jan 31', '2020-01-01 00:00:00', '2020-01-31 00:00:00'}
  {'2020-01-01', 31, 'x', 6, 'MMM dd', 'u', 'Jan 01', 'Feb 05', '2020-01-01 00:00:00', '2020-02-05 00:00:00'}
  {'2020-01-01', 58, 'x', 5, 'MMM dd', 'u', 'Jan 01', 'Feb 26', '2020-01-01 00:00:00', '2020-03-04 00:00:00'}
  {'2020-01-01', 96, 'x', 5, 'MMM', 'u', 'Jan', 'May', '2020-01-01 00:00:00', '2020-05-01 00:00:00'}
  {'2020-01-01', 700, 'x', 9, 'MMM u', '', 'Jan 2020', 'Jan 2022', '2020-01-01 00:00:00', '2022-01-01 00:00:00'}
  {'2020-01-01', 1830, 'x', 6, 'u', '', '2020', '2025', '2020-01-01 00:00:00', '2025-01-04 00:00:00'}
  {'2020-01-01', 2008.83375, 'x', 6, 'u', '', '2020', '2025', '2020-01-01 00:00:00', '2025-07-01 20:00:36'}
  {'2020-01-01', 21914.55, 'x', 6, 'u', '', '2020', '2070', '2020-01-01 00:00:00', '2079-12-31 13:12:00'}
  {'2020-01-15', 40, 'x', 7, 'MMM dd', 'u', 'Jan 15', 'Feb 26', '2020-01-15 00:00:00', '2020-02-26 00:00:00'}
  {'2020-01-01', 8.2, 'y', 10, 'MMM dd', 'u', 'Jan 01', 'Jan 10', '2020-01-01 00:00:00', '2020-01-10 00:00:00'}
  {'2020-01-01', 0.01736111111, 'y', 14, 'HH:mm', 'MMM dd, u', '00:00', '00:26', '2020-01-01 00:00:00', '2020-01-01 00:26:00'}
};
% the default figure follows the screen size: use its size on the calibration screen
f = figure('Visible', 'off', 'Position', [338 144 859 517]);
ax = axes(f);
for k = 1:size(cases, 1)
  c = cases{k};
  d0 = datetime(c{1});
  d1 = d0 + days(c{2});
  cla(ax);
  if c{3} == 'x'
    plot(ax, [d0 d1], [1 2]);
    drawnow();
    r = ax.XAxis;
    lim = ax.XLim;
  else
    plot(ax, [1 2], [d0 d1]);
    drawnow();
    r = ax.YAxis;
    lim = ax.YLim;
  end
  if ~isa(lim, 'datetime')
    lim = datetime(lim, 'ConvertFrom', 'datenum');
  end
  labels = r.TickLabels;
  msg = sprintf('case %d', k);
  assert_isequal(numel(r.TickValues), c{4}, msg);
  assert_isequal(r.TickLabelFormat, c{5}, msg);
  assert_isequal(r.SecondaryLabelFormat, c{6}, msg);
  assert_isequal(labels{1}, c{7}, msg);
  assert_isequal(labels{end}, c{8}, msg);
  assert_isequal(char(lim(1), 'yyyy-MM-dd HH:mm:ss'), c{9}, msg);
  assert_isequal(char(lim(2), 'yyyy-MM-dd HH:mm:ss'), c{10}, msg);
  assert_isequal(r.TickLabelFormatMode, 'auto', msg);
  % datetime labels carry no common power of ten
  assert_isequal(double(r.Exponent), 0, msg);
end
%=============================================================================
% a wider axes fits more labels: 23 seconds tick every 2 seconds
set(f, 'Position', [100 100 1120 420]);
cla(ax);
d0 = datetime(2020, 1, 1);
plot(ax, [d0 d0 + seconds(23)], [1 2]);
drawnow();
assert_isequal(numel(ax.XAxis.TickValues), 13);
assert_isequal(ax.XAxis.TickLabels{2}, '00:00:02');
%=============================================================================
% a given format stays, and an empty one gives the automatic format back
set(f, 'Position', [100 100 560 420]);
cla(ax);
plot(ax, datetime(2020, 1, 1:3), 1:3);
drawnow();
ax.XAxis.TickLabelFormat = 'dd/MM';
drawnow();
assert_isequal(ax.XAxis.TickLabelFormatMode, 'manual');
assert_isequal(ax.XAxis.TickLabels{1}, '01/01');
ax.XAxis.TickLabelFormatMode = 'auto';
drawnow();
assert_isequal(ax.XAxis.TickLabelFormatMode, 'auto');
assert_isequal(ax.XAxis.TickLabelFormat, 'MMM dd, HH:mm');
assert_isequal(ax.XAxis.ReferenceDate, datetime(2020, 1, 1));
delete(f);
%=============================================================================
