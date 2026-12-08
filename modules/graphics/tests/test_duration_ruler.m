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
% duration data gives a DurationRuler whose TickLabelFormat is the data format.
%=============================================================================
f = figure('Visible', 'off');
ax = axes(f);
plot(ax, hours(1:3), 1:3);
drawnow();
assert_istrue(~isempty(strfind(class(ax.XAxis), 'DurationRuler')));
assert_isequal(ax.XAxis.Type, 'durationruler');
assert_isequal(ax.XAxis.TickLabelFormat, 'h');
labels = ax.XTickLabel;
assert_isequal(labels{1}, '1');
assert_isequal(labels{end}, '3');
% automatic limits: the data range, 2.5 % of it past each end; ticks by half hours
assert_isequal(class(ax.XLim), 'duration');
assert_isapprox(hours(ax.XLim), [0.95 3.05], 1e-12);
assert_isapprox(hours(ax.XTick), 1:0.5:3, 1e-12);
assert_isequal(ax.XTickLabel', {'1', '1.5', '2', '2.5', '3'});
% the Y ruler stays numeric
assert_istrue(~isempty(strfind(class(ax.YAxis), 'NumericRuler')));
delete(f);
%=============================================================================
% one-letter formats show plain numbers in the unit of the format
f = figure('Visible', 'off');
ax = axes(f);
plot(ax, minutes(0:10:60), 1:7);
drawnow();
assert_isequal(ax.XAxis.TickLabelFormat, 'm');
assert_isequal(ax.XTickLabel', {'0', '10', '20', '30', '40', '50', '60'});
delete(f);
%=============================================================================
% clock formats show clock fields
f = figure('Visible', 'off');
ax = axes(f);
plot(ax, duration(0, [0 30 90], 0), 1:3);
drawnow();
assert_isequal(ax.XAxis.TickLabelFormat, 'hh:mm:ss');
labels = ax.XTickLabel;
assert_isequal(labels{1}, '00:00:00');
assert_isequal(labels{end}, '01:30:00');
% clock fields step by whole clock units (15 minutes here)
assert_isapprox(minutes(ax.XTick), 0:15:90, 1e-12);
assert_isapprox(minutes(ax.XLim), [-2.25 92.25], 1e-12);
delete(f);
%=============================================================================
% duration Y data, then another display format: the labels are converted
f = figure('Visible', 'off');
ax = axes(f);
plot(ax, 1:3, hours(1:3));
drawnow();
assert_istrue(~isempty(strfind(class(ax.YAxis), 'DurationRuler')));
assert_isequal(ax.YAxis.TickLabelFormat, 'h');
ax.YAxis.TickLabelFormat = 'm';
drawnow();
labels = ax.YTickLabel;
assert_isequal(labels{1}, '60');
assert_isequal(labels{end}, '180');
delete(f);
%=============================================================================
% a narrow axes takes a coarser step, labels never overlap
f = figure('Visible', 'off', 'Position', [100 100 420 320]);
ax = subplot(1, 2, 2, 'Parent', f);
plot(ax, duration(0, [0 30 90], 0), 1:3);
drawnow();
assert_isapprox(minutes(ax.XTick), [0 60], 1e-12);
cla(ax);
plot(ax, hours(1:3), 1:3);
ax.XAxis.TickLabelFormat = 's';
drawnow();
assert_isequal(ax.XTickLabel', {'4000', '6000', '8000', '10000'});
delete(f);
%=============================================================================
% at most ten ticks with a one-unit format, nine with clock fields
f = figure('Visible', 'off');
ax = axes(f);
plot(ax, seconds([0 9]), 1:2);
drawnow();
assert_isapprox(seconds(ax.XTick), 0:9, 1e-12);
cla(ax);
plot(ax, duration(0, [0 40], 0), 1:2);
drawnow();
assert_isapprox(minutes(ax.XTick), 0:5:40, 1e-12);
cla(ax);
plot(ax, duration(0, [0 45], 0), 1:2);
drawnow();
assert_isapprox(minutes(ax.XTick), 0:10:40, 1e-12);
cla(ax);
plot(ax, duration(0, 0, [0 160]), 1:2);
drawnow();
assert_isequal(ax.XTickLabel{2}, '00:00:30');
assert_isequal(numel(ax.XTick), 6);
% clock steps: 15 s, 5 h, 12 h, 2 days
cases = {duration(0, 0, [0 80]), duration([0 32], 0, 0), duration([0 64], 0, 0), duration([0 300], 0, 0)};
seconds2nd = {'00:00:15', '05:00:00', '12:00:00', '48:00:00'};
for k = 1:numel(cases)
  cla(ax);
  plot(ax, cases{k}, 1:2);
  drawnow();
  assert_isequal(ax.XTickLabel{2}, seconds2nd{k});
end
delete(f);
%=============================================================================
