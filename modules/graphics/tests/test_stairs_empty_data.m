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
% Data without columns draw no stair, but the axes are still created. The result is an
% empty Stair array.
calls = {@() stairs([]), @() stairs([], []), @() stairs(zeros(3,0)), @() stairs([], 'r-'), ...
  @() stairs([], [], 'r-'), @() stairs([], [], 'Color', 'r'), @() stairs([], [], 'r-', 'LineWidth', 2), ...
  @() stairs(int8([])), @() stairs(complex([]))};
for k = 1:numel(calls)
  close all
  f = figure('Visible', 'off');
  h = calls{k}();
  asserts.isequal(size(h), [0 1]);
  asserts.isequal(class(h), 'nelson.graphics.chart.primitive.Stair');
  asserts.isequal(numel(f.Children), 1);
  asserts.istrue(isempty(f.Children(1).Children));
end
%=============================================================================
% Each column gives one stair, even when it has no rows.
close all
f = figure('Visible', 'off');
h = stairs(zeros(0,1), zeros(0,1));
asserts.isequal(size(h), [1 1]);
asserts.isequal(h.Type, 'stair');
h = stairs(zeros(1,0));
asserts.isequal(size(h), [1 1]);
h = stairs(zeros(0,3));
asserts.isequal(size(h), [3 1]);
asserts.isequal(numel(gca().Children), 3);
%=============================================================================
% The axes are reset as for any new plot: the line and the limits go.
close all
f = figure('Visible', 'off');
plot(1:3);
ax = gca();
xlim([0 10]);
ax.Tag = 'keep';
h = stairs([], []);
asserts.isequal(size(h), [0 1]);
asserts.istrue(isempty(ax.Children));
asserts.isequal(ax.XLimMode, 'auto');
asserts.isequal(ax.Tag, '');
%=============================================================================
% An explicit axes is reset; the current figure does not change.
close all
f1 = figure('Visible', 'off');
ax1 = axes('Parent', f1);
ax1.Tag = 'keep';
f2 = figure('Visible', 'off');
h = stairs(ax1, [], []);
asserts.isequal(size(h), [0 1]);
asserts.isequal(ax1.Tag, '');
asserts.istrue(isequal(gcf(), f2));
%=============================================================================
% With hold on, nothing drawn takes no color.
close all
f = figure('Visible', 'off');
ax = axes('Parent', f);
hold(ax, 'on');
plot(ax, 1:3);
h = stairs(ax, [], []);
asserts.isequal(size(h), [0 1]);
h = stairs(ax, ones(3,1), zeros(3,0));
asserts.isequal(size(h), [0 1]);
asserts.isequal(ax.ColorOrderIndex, 2);
asserts.isequal(numel(ax.Children), 1);
%=============================================================================
% The two-output form returns empty staircases.
[xb, yb] = stairs([]);
asserts.isequal(size(xb), [0 0]);
asserts.isequal(size(yb), [0 0]);
[xb, yb] = stairs(zeros(0,3));
asserts.isequal(size(xb), [0 3]);
asserts.isequal(size(yb), [0 3]);
[xb, yb] = stairs(zeros(3,0));
asserts.isequal(size(xb), [5 0]);
asserts.isequal(size(yb), [5 0]);
%=============================================================================
% Bad data or properties are errors raised before any figure is created.
close all
msg = _('Dimensions do not match.');
asserts.checkerror('stairs(1:3, [])', msg, 'Nelson:dimagree:dimensionsDoNotMatch');
asserts.checkerror('stairs([], 1:3)', msg, 'Nelson:dimagree:dimensionsDoNotMatch');
asserts.checkerror('stairs(zeros(0,1), 1:3)', msg, 'Nelson:dimagree:dimensionsDoNotMatch');
asserts.checkerror('stairs(zeros(0,0,2))', _('Y must be a vector or matrix.'), 'Nelson:stairs:invalidY');
asserts.checkerror('stairs({}, {})', _('Wrong number of output arguments.'), ...
  'Nelson:stairs:wrongNumberOfOutputArguments');
asserts.checkerror('stairs([], [], ''Parent'', 5)', _('Parent must be an axes, hggroup or hgtransform object.'), ...
  'Nelson:graphics:invalidParentType');
asserts.checkerror('stairs([], [], ''BadProp'', 1)', _('Invalid LineSpec string.'), 'Nelson:stairs:invalidLineSpec');
asserts.istrue(isempty(groot().Children));
%=============================================================================
close all
%=============================================================================
