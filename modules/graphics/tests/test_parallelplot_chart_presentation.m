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
% A parallelplot stands for the axes that draws it: it is the current axes and the
% child of the figure, its inside is hidden from searches, and the functions that
% need an axes are refused.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
p = parallelplot(magic(4), 'GroupData', [1; 2; 1; 2]);
assert_isequal(gca, p);
assert_isequal(f.CurrentAxes, p);
assert_isequal(f.Children, p);
assert_isequal(p.Parent, f);
assert_isequal(numel(findall(f, 'Type', 'axes')), 0);
assert_isequal(numel(findall(f, 'Type', 'legend')), 0);
assert_isequal(numel(findall(f, 'Type', 'line')), 0);
assert_isequal(numel(findobj(f)), 2);
%=============================================================================
% the legend is the LegendVisible property of the chart
legend(p, 'off');
assert_isequal(char(p.LegendVisible), 'off');
legend(p);
assert_isequal(char(p.LegendVisible), 'on');
legend(p, 'toggle');
assert_isequal(char(p.LegendVisible), 'off');
legend('show');
assert_isequal(char(p.LegendVisible), 'on');
legend('hide');
assert_isequal(char(p.LegendVisible), 'off');
assert_istrue(refused(@() legend(p, 'boxoff')));
assert_istrue(refused(@() legend(p, 'a', 'b')));
assert_istrue(outputRefused(@() legend(p)));
%=============================================================================
% titles and labels act on the chart
title(p, 'T');
xlabel(p, 'X');
ylabel('Y');
assert_isequal(char(p.Title), 'T');
assert_isequal(char(p.CoordinateLabel), 'X');
assert_isequal(char(p.DataLabel), 'Y');
assert_istrue(outputRefused(@() title(p, 'T')));
assert_istrue(outputRefused(@() xlabel(p, 'X')));
%=============================================================================
% functions that need an axes are refused
assert_istrue(refused(@() colorbar(p)));
assert_istrue(refused(@() hold(p, 'on')));
assert_istrue(refused(@() grid(p, 'on')));
assert_istrue(refused(@() axis(p, 'off')));
assert_istrue(refused(@() xlim(p, [0 1])));
assert_istrue(refused(@() ylim([0 1])));
assert_istrue(refused(@() zlim([0 1])));
assert_istrue(refused(@() clim(p, [0 1])));
assert_istrue(refused(@() cla(p)));
assert_istrue(refused(@() view(2)));
assert_istrue(refused(@() zlabel('z')));
assert_istrue(refused(@() subtitle('s')));
assert_istrue(refused(@() text(1, 1, 'a')));
assert_istrue(refused(@() line(1:2, 1:2)));
assert_istrue(isgraphics(p));
%=============================================================================
% a new plot takes the place of the chart
plot(1:3);
assert_isfalse(isgraphics(p));
assert_isequal(numel(f.Children), 1);
assert_isequal(f.Children.Type, 'axes');
close(f);
%=============================================================================
% the chart goes with all it owns
f = figure('Visible', 'off');
p = parallelplot(magic(4), 'GroupData', [1; 2; 1; 2]);
delete(p);
assert_isequal(numel(f.Children), 0);
close(f);
%=============================================================================
% a new parent takes the chart and its legend
f = figure('Visible', 'off');
p = parallelplot(magic(4), 'GroupData', [1; 2; 1; 2]);
f2 = figure('Visible', 'off');
p.Parent = f2;
assert_isequal(numel(f.Children), 0);
assert_isequal(f2.Children, p);
assert_isequal(p.Parent, f2);
close(f);
close(f2);
%=============================================================================
% the groups of a chart drawn from a table come from its GroupVariable
f = figure('Visible', 'off');
T = table([1; 2; 3; 4], [4; 3; 2; 1], categorical({'a'; 'b'; 'a'; 'b'}), ...
  'VariableNames', {'X', 'Y', 'G'});
p = parallelplot(T, 'GroupVariable', 'G');
assert_istrue(refused(@() set(p, 'GroupData', [1; 2; 1; 2])));
p.GroupVariable = 'X';
assert_isequal(p.GroupData(:)', [1 2 3 4]);
close(f);
%=============================================================================
% labels given as text are kept as given, a label a row
f = figure('Visible', 'off');
p = parallelplot(magic(3), 'CoordinateTickLabels', 'abc');
assert_isequal(p.CoordinateTickLabels, 'abc');
p.CoordinateTickLabels = 'xy';
assert_isequal(p.CoordinateTickLabels, 'xy');
p.CoordinateTickLabels = ['ab'; 'cd'; 'ef'];
assert_isequal(size(p.CoordinateTickLabels), [3 2]);
p.CoordinateTickLabels = {'a', 'b'};
assert_isequal(p.CoordinateTickLabels, {'a'; 'b'});
close(f);
%=============================================================================
% the legend writes at 0.9 of the font of the chart, which follows the figure size
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
p = parallelplot(magic(4), 'GroupData', [1; 2; 1; 2]);
drawnow();
assert_isequal(p.FontSize, 10);
f.Position = [100 100 300 220];
drawnow();
assert_isequal(p.FontSize, 9);
state = [];
if isprop(p, 'UserData')
  % the chart state of this implementation
  state = p.UserData;
end
if isstruct(state) && isfield(state, 'Legend')
  assert_isapprox(state.Legend.FontSize, 8.1, 1e-12);
end
close(f);
%=============================================================================
% hidden, the legend gives its room back: the chart is the one drawn without legend
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
X = magic(5);
p = parallelplot(X, 'GroupData', [1; 2; 1; 2; 1]);
p.LegendVisible = 'off';
drawnow();
f2 = figure('Visible', 'off', 'Position', [100 100 560 420]);
p2 = parallelplot(X, 'GroupData', [1; 2; 1; 2; 1], 'LegendVisible', 'off');
drawnow();
assert_isapprox(p.Position, p2.Position, 1e-12);
if isprop(p, 'UserData')
  % the ticks of this implementation, moved in place
  assert_isequal(tickPlaces(p), tickPlaces(p2));
end
p.LegendVisible = 'on';
drawnow();
assert_istrue(p.Position(3) < p2.Position(3));
close(f);
close(f2);
%=============================================================================
function tf = refused(fn)
  tf = false;
  try
    fn();
  catch
    tf = true;
  end
end
%=============================================================================
function tf = outputRefused(fn)
  tf = false;
  try
    v = fn(); %#ok<NASGU>
  catch
    tf = true;
  end
end
%=============================================================================
%=============================================================================
function places = tickPlaces(p)
  state = p.UserData;
  handles = state.TickHandles;
  places = zeros(numel(handles), 2);
  for k = 1:numel(handles)
    if strcmp(handles(k).Type, 'text')
      places(k, :) = handles(k).Position(1:2);
    else
      places(k, :) = handles(k).XData;
    end
  end
end
%=============================================================================
