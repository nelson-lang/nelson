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
% ruler2num and num2ruler, and the axes CurrentPoint on datetime, duration and
% categorical rulers: the numbers of the ruler (days from the ReferenceDate, the
% unit of the tick labels, category numbers from 1).
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f, 'Units', 'pixels', 'Position', [61 51 300 220]);
t = datetime(2026, 1, 1) + days(0:9);
plot(ax, t, 1:10);
drawnow();
assert_isequal(ax.XAxis.ReferenceDate, datetime(2026, 1, 1));
assert_isapprox(current_point(f, ax, [200 150]), [4.185 4.522727273], 1e-9);
assert_isequal(ruler2num(t([1 5]), ax.XAxis), [0 4]);
value = num2ruler([0 4.5], ax.XAxis);
assert_isequal(class(value), 'datetime');
assert_isequal(value.Format, 'dd-MMM-uuuu');
assert_isequal(value, datetime(2026, 1, 1) + days([0 4.5]));
point = current_point(f, ax, [200 150]);
assert_isequal(num2ruler(point(1), ax.XAxis), datetime(2026, 1, 1) + days(4.185));
assert_isequal(size(num2ruler([1 2; 3 4], ax.XAxis)), [2 2]);
% numbers pass through as double
assert_isequal(ruler2num(int8(3), ax.XAxis), 3);
assert_isequal(ruler2num(5, ax.YAxis), 5);
assert_checkerror('ruler2num(''a'', ax.XAxis)', ...
  'Value to convert must be a numeric or datetime array.', 'Nelson:ruler2num:datetimeExpected');
assert_checkerror('num2ruler(datetime(2026, 1, 1), ax.XAxis)', ...
  'Data input must be numeric.', 'Nelson:num2ruler:numericExpected');
assert_checkerror('num2ruler(3, ax)', ...
  'Second input must be a ruler object from an axes.', 'Nelson:num2ruler:rulerExpected');
assert_checkerror('ruler2num(3, 5)', ...
  'Second input must be a ruler object from an axes.', 'Nelson:num2ruler:rulerExpected');
%=============================================================================
% duration: the unit of the tick labels, in their format
cla(ax);
plot(ax, hours(0:9), 1:10);
drawnow();
assert_isapprox(current_point(f, ax, [200 150]), [4.16925 4.522727273], 1e-9);
assert_isequal(ruler2num(hours([1 3]), ax.XAxis), [1 3]);
value = num2ruler([0 4.5], ax.XAxis);
assert_isequal(value, hours([0 4.5]));
assert_isequal(value.Format, 'h');
cla(ax);
plot(ax, minutes(0:30:300), 1:11);
drawnow();
assert_isequal(ruler2num(minutes(90), ax.XAxis), 90);
assert_isequal(num2ruler(2, ax.XAxis), minutes(2));
assert_checkerror('ruler2num(''a'', ax.XAxis)', ...
  'Value to convert must be a numeric or duration array.', 'Nelson:ruler2num:durationExpected');
%=============================================================================
% categorical: the nearest category, the first or the last one beyond them
delete(ax);
ax = axes(f, 'Units', 'pixels', 'Position', [61 51 300 220]);
bar(ax, categorical({'a', 'b', 'c'}), [1 2 3]);
drawnow();
assert_isapprox(current_point(f, ax, [200 150]), [1.867 1.356818182], 1e-9);
assert_isequal(ruler2num(categorical({'b', 'c'}), ax.XAxis), [2 3]);
value = num2ruler([1 2.4 2.6 3 5], ax.XAxis);
assert_isequal(class(value), 'categorical');
assert_isequal(cellstr(value), {'a', 'b', 'c', 'c', 'c'});
assert_checkerror('ruler2num({''b''}, ax.XAxis)', ...
  'Value to convert must be a numeric or categorical array.', 'Nelson:ruler2num:categoricalExpected');
%=============================================================================
% numeric ruler: unchanged, class included
assert_isequal(ruler2num([1 2], ax.YAxis), [1 2]);
assert_isequal(num2ruler(int8(1), ax.YAxis), int8(1));
assert_checkerror('ruler2num(datetime(2026, 1, 1), ax.YAxis)', ...
  'Value to convert must be a numeric array.', 'Nelson:ruler2num:numericExpected');
close(f);
%=============================================================================
function p = current_point(f, ax, pixel)
  nelson.graphics.internal.figureMouseEvent(f, 'press', pixel, 'web');
  nelson.graphics.internal.figureMouseEvent(f, 'release', pixel, 'web');
  p = ax.CurrentPoint(1, 1:2);
end
%=============================================================================
