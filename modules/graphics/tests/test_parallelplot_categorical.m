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
% Categorical, string, text and logical table variables are coordinates of a
% parallelplot: the categories present stand evenly from the bottom to the top of
% the range of the chart, named by their ticks, a missing value is left out.
% Grouped rows show a legend at the top right of the chart, which leaves it room.
%=============================================================================
f = figure('Visible', 'off');
c = categorical({'b'; 'a'; 'c'; 'a'; 'b'}, {'a', 'b', 'c', 'd'});
T = table(c, [1; 2; 3; 4; 5], 'VariableNames', {'C', 'N'});
h = parallelplot(T, 'Jitter', 0);
assert_isequal(h.CoordinateVariables, {'C', 'N'});
assert_isequal(h.UserData.NormalizedData, [0.5 0; 0 0.25; 1 0.5; 0 0.75; 0.5 1]);
assert_isequal(tick_texts(h), {'a', 'b', 'c', '1', '1.5', '2', '2.5', '3', '3.5', '4', '4.5', '5'});
% given by their indices, in that order
h = parallelplot(T, 'CoordinateVariables', [2 1], 'Jitter', 0);
assert_isequal(h.CoordinateTickLabels, {'N'; 'C'});
assert_isequal(h.CoordinateVariables, [2 1]);
assert_isequal(h.UserData.NormalizedData(:, 2), [0.5; 0; 1; 0; 0.5]);
%---------------------------------------------------------------------------
% without normalization the categories spread over the range of the data, 0 to 1
% at least
N = normalized(table(c, [3; 4; 5; 6; 7], 'VariableNames', {'C', 'N'}));
assert_isequal(N, [3.5 3; 0 4; 7 5; 0 6; 3.5 7]);
N = normalized(table(c, [-3; 4; 5; 6; 7], 'VariableNames', {'C', 'N'}));
assert_isequal(N, [2 -3; -3 4; 7 5; -3 6; 2 7]);
N = normalized(table(c, [-3; -4; -5; -6; -7], 'VariableNames', {'C', 'N'}));
assert_isequal(N, [-3 -3; -7 -4; 1 -5; -7 -6; -3 -7]);
N = normalized(table(c, c, 'VariableNames', {'A', 'B'}));
assert_isequal(N, [0.5 0.5; 0 0; 1 1; 0 0; 0.5 0.5]);
%---------------------------------------------------------------------------
% strings, text and logical values: sorted categories, false before true
h = parallelplot(table(["x"; "y"; "x"; "z"; "y"], [true; false; true; true; false], ...
  'VariableNames', {'S', 'L'}), 'Jitter', 0);
assert_isequal(h.UserData.NormalizedData, [0 1; 0.5 0; 0 1; 1 1; 0.5 0]);
assert_isequal(tick_texts(h), {'x', 'y', 'z', 'false', 'true'});
h = parallelplot(table({'x'; 'y'; 'x'; 'z'; 'y'}, [1; 2; 3; 4; 5], 'VariableNames', {'S', 'N'}), ...
  'Jitter', 0);
assert_isequal(h.UserData.NormalizedData(:, 1), [0; 0.5; 0; 1; 0.5]);
% a single category stands half way up
h = parallelplot(table(categorical({'a'; 'a'; 'a'}), [1; 2; 3], 'VariableNames', {'C', 'N'}), ...
  'Jitter', 0);
assert_isequal(h.UserData.NormalizedData(:, 1), [0.5; 0.5; 0.5]);
% ordinal categories keep their order, a missing value is left out
o = categorical({'lo'; 'hi'; ''; 'mid'}, {'lo', 'mid', 'hi'}, 'Ordinal', true);
h = parallelplot(table([1; 2; 3; 4], o, 'VariableNames', {'N', 'O'}), 'Jitter', 0);
assert_isequal(h.UserData.NormalizedData(:, 2), [0; 1; NaN; 0.5]);
assert_isequal(tick_texts(h), {'1', '1.5', '2', '2.5', '3', '3.5', '4', 'lo', 'mid', 'hi'});
%---------------------------------------------------------------------------
% the jitter of a coordinate is shared between its categories
u = rand(RandStream('dsfmt19937', 'Seed', 0), 5, 1) - 0.5;
h = parallelplot(T, 'Jitter', 1);
offsets = h.UserData.NormalizedData - [0.5 0; 0 0.25; 1 0.5; 0 0.75; 0.5 1];
assert_isapprox(offsets, [u / 3, u / 5], 1e-12);
close(f);
%=============================================================================
% the legend shows as soon as the rows are grouped, until LegendVisible is given
f = figure('Visible', 'off');
d = magic(4);
h = parallelplot(d, 'GroupData', [1 1 2 2]);
assert_isequal(char(h.LegendVisible), 'on');
assert_isequal(h.LegendVisibleMode, 'auto');
h = parallelplot(d);
assert_isequal(char(h.LegendVisible), 'off');
h.GroupData = [1 1 2 2];
assert_isequal(char(h.LegendVisible), 'on');
h.GroupData = [];
assert_isequal(char(h.LegendVisible), 'off');
h = parallelplot(d, 'GroupData', [1 1 1 1]);
assert_isequal(char(h.LegendVisible), 'on');
h = parallelplot(d, 'GroupData', [1 1 2 2], 'LegendVisible', 'off');
assert_isequal(char(h.LegendVisible), 'off');
assert_isequal(h.LegendVisibleMode, 'manual');
h = parallelplot(d);
h.LegendVisible = 'off';
assert_isequal(h.LegendVisibleMode, 'manual');
h.GroupData = [1 1 2 2];
assert_isequal(char(h.LegendVisible), 'off');
%---------------------------------------------------------------------------
% a group variable set later groups the rows, set to empty it ungroups them
G = table([1; 2; 3], [4; 5; 6], categorical({'x'; 'y'; 'x'}), 'VariableNames', {'A', 'B', 'G'});
h = parallelplot(G);
assert_isequal(h.CoordinateVariables, {'A', 'B', 'G'});
h.GroupVariable = 'G';
assert_isequal(h.GroupData, categorical({'x'; 'y'; 'x'}));
assert_isequal(char(h.LegendVisible), 'on');
assert_isequal(h.UserData.Legend.Title.String, 'G');
h.GroupVariable = '';
assert_isequal(size(h.GroupData), [0 0]);
assert_isequal(char(h.LegendVisible), 'off');
assert_isequal(h.LegendVisibleMode, 'auto');
close(f);
%=============================================================================
% the legend: one entry a group in the order the groups come, the group variable
% as title, 16 points in from the right of the figure and 8 points beside the box
W = 560;
H = 420;
f = figure('Visible', 'off', 'Position', [100 100 W H]);
h = parallelplot(T, 'GroupVariable', 'C');
drawnow();
lg = h.UserData.Legend;
assert_isequal(lg.Type, 'legend');
assert_isequal(lg.Location, 'northeastoutside');
assert_isequal(lg.String, {'b', 'a', 'c'});
assert_isequal(lg.Title.String, 'C');
assert_isequal(lg.Title.FontWeight, 'bold');
assert_isapprox(lg.FontSize, 0.9 * h.FontSize, 1e-12);
assert_isequal(char(lg.PickableParts), 'none');
box = h.Position .* [W H W H];
place = lg.Position .* [W H W H];
assert_isapprox(place(1) + place(3), W - 16 * 96 / 72, 1e-6);
assert_isapprox(place(1) - (box(1) + box(3)), 8 * 96 / 72, 1e-6);
assert_isapprox(place(2) + place(4), box(2) + box(4), 1e-6);
assert_isapprox(box(1), 0.13 * W, 1e-6);
% hidden, the legend gives its room back
h.LegendVisible = 'off';
drawnow();
assert_istrue(isvalid(lg));
assert_isequal(char(lg.Visible), 'off');
assert_isapprox(h.Position(3), 0.775, 1e-12);
% a legend title given wins over the group variable
h = parallelplot(T, 'GroupVariable', 'C', 'LegendTitle', 'Groups');
assert_isequal(h.UserData.Legend.Title.String, 'Groups');
close(f);
%=============================================================================
function N = normalized(tbl)
  h = parallelplot(tbl, 'DataNormalization', 'none', 'Jitter', 0);
  N = h.UserData.NormalizedData;
end
%=============================================================================
function texts = tick_texts(h)
  t = h.UserData.TickHandles;
  t = t(strcmp(get(t, 'Type'), 'text'));
  texts = reshape(get(t, 'String'), 1, []);
end
%=============================================================================
