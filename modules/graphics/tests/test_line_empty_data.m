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
% Empty coordinates draw no line and create no figure or axes; the property
% pairs that follow are not read. The result is an empty Line array.
calls = {@() line([], []), @() line([], [], []), @() line(zeros(0,1), zeros(0,1)), ...
  @() line(zeros(1,0), zeros(1,0)), @() line(zeros(0,3), zeros(0,3)), @() line(zeros(3,0), zeros(3,0)), ...
  @() line(zeros(0,3), zeros(0,3), zeros(0,3)), @() line([], [], 'Color', 'r'), ...
  @() line([], [], 'Parent', 5), @() line([], [], 'BadProp', 1), @() line(int8([]), int8([])), ...
  @() line(datetime.empty(0,1), zeros(0,1))};
for k = 1:numel(calls)
  close all
  h = calls{k}();
  asserts.isequal(size(h), [0 1]);
  asserts.isequal(class(h), 'nelson.graphics.chart.primitive.Line');
  asserts.istrue(isempty(groot().Children));
end
close all
line([], []);
asserts.istrue(isempty(groot().Children));
%=============================================================================
% The name-value form still creates a line.
close all
f = figure('Visible', 'off');
h = line('XData', [], 'YData', []);
asserts.isequal(size(h), [1 1]);
asserts.isequal(numel(gca().Children), 1);
%=============================================================================
% A figure without axes gets none.
close all
f = figure('Visible', 'off');
h = line([], []);
asserts.isequal(size(h), [0 1]);
asserts.istrue(isempty(f.Children));
%=============================================================================
% Existing axes keep their line, limits and color index.
close all
f = figure('Visible', 'off');
p = plot(1:3);
hold on
ax = gca();
xlim([0 10]);
h = line([], []);
asserts.isequal(size(h), [0 1]);
asserts.istrue(isgraphics(p));
asserts.isequal(numel(ax.Children), 1);
asserts.isequal(ax.XLim, [0 10]);
asserts.isequal(ax.XLimMode, 'manual');
asserts.isequal(ax.ColorOrderIndex, 2);
%=============================================================================
% An explicit axes, given first or as 'Parent', gets no child and stays as is.
close all
f1 = figure('Visible', 'off');
ax1 = axes('Parent', f1);
ax1.Tag = 'keep';
f2 = figure('Visible', 'off');
h = line(ax1, [], []);
asserts.isequal(size(h), [0 1]);
h = line([], [], 'Parent', ax1);
asserts.isequal(size(h), [0 1]);
asserts.istrue(isempty(ax1.Children));
asserts.isequal(ax1.Tag, 'keep');
asserts.istrue(isequal(gcf(), f2));
asserts.istrue(isempty(f2.Children));
%=============================================================================
% An empty array next to a nonempty one, data with more than 2 dimensions or a
% bad data type is an error raised before any figure is created.
close all
msg = _('Dimensions do not match.');
asserts.checkerror('line(1:3, [])', msg, 'Nelson:dimagree:dimensionsDoNotMatch');
asserts.checkerror('line([], 1:3)', msg, 'Nelson:dimagree:dimensionsDoNotMatch');
asserts.checkerror('line(zeros(0,1), 1:3)', msg, 'Nelson:dimagree:dimensionsDoNotMatch');
asserts.checkerror('line([], [], 1:3)', msg, 'Nelson:dimagree:dimensionsDoNotMatch');
asserts.checkerror('line(zeros(0,0,2), zeros(0,0,2))', sprintf(_('%s must be 2-D.'), 'Data'), 'Nelson:expected2D');
asserts.checkerror('line({}, {})', _('Invalid input arguments.'), 'Nelson:graphics:invalidInputArguments');
asserts.istrue(isempty(groot().Children));
%=============================================================================
close all
%=============================================================================
