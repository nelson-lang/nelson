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
% Empty data draw no line and create no figure or axes; the result is an empty Line array.
calls = {@() plot(zeros(0,1), zeros(0,1), '-'), @() plot([], []), @() plot([]), @() plot(zeros(0,3)), ...
  @() plot(zeros(3,0)), @() plot(zeros(1,0), 'o'), @() plot([], [], 'r-', 'LineWidth', 2), ...
  @() plot([], [], 'DisplayName', 'a'), @() plot(zeros(0,3), zeros(0,2)), @() plot(zeros(2,0), zeros(0,3)), ...
  @() plot([], [], 'r', [], [], 'b'), @() plot(int8([])), @() plot(zeros(0,1) + 1i), ...
  @() plot(datetime.empty(0,1), zeros(0,1)), @() plot(categorical.empty(0,1), zeros(0,1)), ...
  @() plot3([], [], []), @() plot3([], [], [], 'r-'), @() plot3(zeros(0,1), zeros(1,0), []), ...
  @() semilogx([], []), @() semilogy([], [], 'r'), @() loglog([])};
for k = 1:numel(calls)
  close all
  h = calls{k}();
  asserts.isequal(size(h), [0 1]);
  asserts.isequal(class(h), 'nelson.graphics.chart.primitive.Line');
  asserts.istrue(isempty(groot().Children));
end
close all
plot([], []);
asserts.istrue(isempty(groot().Children));
%=============================================================================
% A figure without axes gets none.
close all
f = figure('Visible', 'off');
h = plot([], []);
asserts.isequal(size(h), [0 1]);
asserts.istrue(isempty(f.Children));
%=============================================================================
% Existing axes are not reset: the line and the manual limits stay.
close all
f = figure('Visible', 'off');
p = plot(1:3);
xlim([0 10]);
ax = gca();
h = plot(zeros(0,1), zeros(0,1));
asserts.isequal(size(h), [0 1]);
asserts.istrue(isgraphics(p));
asserts.isequal(numel(ax.Children), 1);
asserts.isequal(ax.XLim, [0 10]);
asserts.isequal(ax.XLimMode, 'manual');
%=============================================================================
% Same with an explicit axes, given first or as 'Parent'.
close all
f = figure('Visible', 'off');
ax = axes('Parent', f);
ax.Tag = 'keep';
ax.XLim = [0 5];
h = plot(ax, [], []);
asserts.isequal(size(h), [0 1]);
h = plot([], [], 'Parent', ax);
asserts.isequal(size(h), [0 1]);
asserts.isequal(ax.Tag, 'keep');
asserts.isequal(ax.XLim, [0 5]);
asserts.istrue(isempty(ax.Children));
%=============================================================================
% The current figure and axes do not change.
close all
f1 = figure('Visible', 'off');
ax1 = axes('Parent', f1);
f2 = figure('Visible', 'off');
plot(ax1, []);
asserts.istrue(isequal(gcf(), f2));
asserts.istrue(isempty(f2.Children));
%=============================================================================
% An hggroup target gets no child.
close all
f = figure('Visible', 'off');
g = hggroup(axes('Parent', f));
h = plot(g, [], []);
asserts.isequal(size(h), [0 1]);
asserts.istrue(isempty(g.Children));
%=============================================================================
% With hold on, an empty series takes no color.
close all
f = figure('Visible', 'off');
ax = axes('Parent', f);
hold(ax, 'on');
plot(ax, 1:3);
asserts.isequal(ax.ColorOrderIndex, 2);
plot(ax, [], []);
asserts.isequal(ax.ColorOrderIndex, 2);
h = plot(ax, [], [], 1:3, 2:4);
asserts.isequal(size(h), [1 1]);
asserts.isequal(h.Color, ax.ColorOrder(2, :));
asserts.isequal(ax.ColorOrderIndex, 3);
%=============================================================================
% In a call with data, the empty series are left out.
close all
f = figure('Visible', 'off');
h = plot([], [], 1:3, 4:6, 'DisplayName', 'b');
asserts.isequal(size(h), [1 1]);
asserts.isequal(h.DisplayName, 'b');
asserts.isequal(h.Color, gca().ColorOrder(1, :));
h = plot(1:3, 4:6, 'b', [], [], 'r', 1:3, 1:3);
asserts.isequal(size(h), [2 1]);
asserts.isequal(numel(gca().Children), 2);
%=============================================================================
% A Line joined to the empty result stays a Line.
close all
f = figure('Visible', 'off');
p = plot(1:3);
h = plot([], []);
asserts.isequal(size(isgraphics(h)), [0 1]);
c = [h; p];
asserts.isequal(class(c), 'nelson.graphics.chart.primitive.Line');
asserts.isequal(size(c), [1 1]);
asserts.checkerror('nelson.graphics.internal.emptyGraphicsArray(''nosuchtype'')', ...
  sprintf(_('Invalid Graphics object type name:%s'), 'nosuchtype'), 'Nelson:graphics:invalidTypeName');
%=============================================================================
% semilogx keeps the scale of the axes when nothing is drawn.
close all
f = figure('Visible', 'off');
plot(1:3);
ax = gca();
semilogx([], []);
loglog([]);
asserts.isequal(ax.XScale, 'linear');
asserts.isequal(ax.YScale, 'linear');
asserts.isequal(numel(ax.Children), 1);
%=============================================================================
% plot3 keeps a 2-D view when nothing is drawn.
close all
f = figure('Visible', 'off');
plot(1:3);
ax = gca();
plot3([], [], []);
asserts.isequal(ax.View, [0 90]);
asserts.isequal(numel(ax.Children), 1);
h = plot3([], [], [], 1:3, 1:3, 1:3);
asserts.isequal(size(h), [1 1]);
asserts.isequal(ax.View, [-37.5 30]);
%=============================================================================
% An empty array next to a nonempty one, data with more than 2 dimensions or a
% bad data type is an error raised before any figure is created.
close all
msg = _('Dimensions do not match.');
asserts.checkerror('plot(1:3, [])', msg, 'Nelson:dimagree:dimensionsDoNotMatch');
asserts.checkerror('plot(zeros(0,1), 1:3)', msg, 'Nelson:dimagree:dimensionsDoNotMatch');
asserts.checkerror('plot(1:3, zeros(3,0))', msg, 'Nelson:dimagree:dimensionsDoNotMatch');
asserts.checkerror('plot([1 2; 3 4], zeros(2,0))', msg, 'Nelson:dimagree:dimensionsDoNotMatch');
asserts.checkerror('plot([], [], 1:3, [])', msg, 'Nelson:dimagree:dimensionsDoNotMatch');
asserts.checkerror('plot3([], [], 1:3)', msg, 'Nelson:dimagree:dimensionsDoNotMatch');
asserts.checkerror('plot(zeros(0,0,2))', sprintf(_('%s must be 2-D.'), 'Data'), 'Nelson:expected2D');
asserts.checkerror('plot({}, {})', _('Invalid input arguments.'), 'Nelson:graphics:invalidInputArguments');
asserts.checkerror('plot('''', '''')', _('Invalid input arguments.'), 'Nelson:graphics:invalidInputArguments');
asserts.checkerror('plot()', _('Not enough input arguments.'), 'Nelson:notEnoughInputs');
asserts.checkerror('plot3()', _('Not enough input arguments.'), 'Nelson:notEnoughInputs');
asserts.checkerror('plot3(zeros(0,3))', _('Not enough input arguments.'), 'Nelson:notEnoughInputs');
asserts.checkerror('plot([], [], ''Parent'', 5)', _('Parent must be an axes, hggroup or hgtransform object.'), ...
  'Nelson:graphics:invalidParentType');
asserts.checkerror('plot3([], [], [], ''Parent'', 5)', _('Parent must be an axes, hggroup or hgtransform object.'), ...
  'Nelson:graphics:invalidParentType');
asserts.istrue(isempty(groot().Children));
%=============================================================================
close all
%=============================================================================
