%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 2-->
% <--ADV-CLI MODE-->
%=============================================================================
f = figure('Visible', 'off');
X = [1 10 100; 2 20 50; 3 30 0];
% without jitter, the rows stand on their values
h = parallelplot(X, 'CoordinateTickLabels', {'A', 'B', 'C'}, 'LineWidth', 2, 'Jitter', 0);
asserts.istrue(isgraphics(h, 'parallelplot'));
asserts.isequal(h.Type, 'parallelplot');
asserts.isequal(h.Data, X);
asserts.isequal(h.CoordinateTickLabels, {'A'; 'B'; 'C'});
asserts.isequal(h.DataNormalization, 'range');
asserts.isequal(h.LineWidth, 2);
state = h.UserData;
asserts.isequal(state.ChartType, 'parallelplot');
asserts.isequal(state.CoordinateTickLabels, {'A'; 'B'; 'C'});
asserts.isequal(size(state.DataHandles), [3 1]);
asserts.isequal(state.DataLimits, [1 10 0; 3 30 100]);
asserts.isequal(state.DataHandles(1).LineWidth, 2);
asserts.isequal(state.NormalizedData(1, :), [0 0 1]);
close(f);
%=============================================================================
f = figure('Visible', 'off');
h = parallelplot(X);
asserts.isequal(h.CoordinateTickLabels, ['1'; '2'; '3']);
asserts.isequal(h.LineWidth, 1);
asserts.isequal(h.UserData.DataHandles(1).LineWidth, 1);
% the x ruler of the white axes is the baseline
asserts.isequal(h.UserData.BaselineHandle.Color, [33 33 33] / 255);
asserts.isequal(hostAxes(h).Color, [1 1 1]);
tickText = gobjects(0, 1);
tickLines = gobjects(0, 1);
for k = 1:numel(h.UserData.TickHandles)
  if isgraphics(h.UserData.TickHandles(k), 'text')
    tickText(end + 1, 1) = h.UserData.TickHandles(k);
  else
    tickLines(end + 1, 1) = h.UserData.TickHandles(k);
  end
end
asserts.istrue(~isempty(tickText));
asserts.istrue(~isempty(tickLines));
asserts.isapprox(tickLines(1).XData, [1 1.03], 1e-12);
% ticks point into the chart
asserts.isapprox(tickLines(end).XData, [3 2.97], 1e-12);
lastTickText = tickText(end);
asserts.isequal(lastTickText.HorizontalAlignment, 'left');
asserts.istrue(lastTickText.Position(1) > 3);
close(f);
%=============================================================================
f = figure('Visible', 'off');
h = parallelplot([1 4; 2 5; 3 6], 'GroupData', [1; 1; 2], 'LegendVisible', 'on');
state = h.UserData;
asserts.isequal(h.Type, 'parallelplot');
asserts.isequal(size(state.Data), [3 2]);
asserts.isequal(state.GroupData, [1; 1; 2]);
asserts.isequal(state.Legend.Type, 'legend');
asserts.isequal(state.Legend.String, {'1', '2'});
asserts.isequal(state.Legend.Location, 'northeastoutside');
close(f);
%=============================================================================
f = figure('Visible', 'off');
T = table([1; 2; 3], [4; 5; 6], {'a'; 'a'; 'b'}, 'VariableNames', {'A', 'B', 'G'});
h = parallelplot(T, 'CoordinateVariables', {'A', 'B'}, 'GroupVariable', 'G');
asserts.isequal(h.CoordinateVariables, {'A', 'B'});
asserts.isequal(h.GroupVariable, 'G');
asserts.isequal(h.GroupData, {'a'; 'a'; 'b'});
asserts.isequal(h.CoordinateTickLabels, {'A'; 'B'});
close(f);
%=============================================================================
f = figure('Visible', 'off');
asserts.checkerror('ax = axes(); parallelplot(ax, X(:, 1:2));', ...
  getString(message('Nelson:parallelplot:parallelCoordinatesPlotCannotBeA')));
h = parallelplot(X(:, 1:2), 'DataNormalization', 'none', 'Color', 'r', 'Jitter', 0);
asserts.isequal(h.UserData.NormalizedData, X(:, 1:2));
asserts.isequal(h.DataNormalization, 'none');
asserts.isequal(h.Color, [1 0 0]);
% the rows carry the chart color with LineAlpha as their transparency
asserts.isequal(h.UserData.DataHandles(1).Color, [1 0 0 0.7]);
close(f);
%=============================================================================
asserts.checkerror('parallelplot();', getString(message('Nelson:narginchk:notEnoughInputs')));
asserts.checkerror('parallelplot({1, 2});', getString(message('Nelson:parallelplot:numericMatrixOrExpected')));
asserts.checkerror('parallelplot([1 2; 3 4], ''GroupData'', [1 2 3]);', ...
  getString(message('Nelson:parallelplot:invalidGroupData')));
asserts.checkerror('parallelplot([1 2; 3 4], ''DataNormalization'', ''zscore'');', ...
  getString(message('Nelson:parallelplot:invalidDataNormalization')));
asserts.checkerror('parallelplot([1 2; 3 4], ''CoordinateLabels'', {''A'', ''B''});', ...
  getString(message('Nelson:graphics:unsupportedProperty', 'parallelplot')));
asserts.checkerror('T = table([1; 2], [3; 4], ''VariableNames'', {''A'', ''B''}); parallelplot(T, {''A''});', ...
  getString(message('Nelson:parallelplot:specifyTheGroupVariableUsing')));
%=============================================================================
function ax = hostAxes(h)
  % the axes that draws the chart, kept in the chart state
  state = h.UserData;
  ax = state.Axes;
end
%=============================================================================
