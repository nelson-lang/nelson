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
% parallelplot layout: the chart takes the 'loose' box of its outer box, with
% bottom and top margins that also leave 8 points around its coordinate names,
% coordinate label and title. Without a FontSize given, the chart font follows
% the figure size as the font of an axes does; each coordinate ruler takes the
% finest step of at least a tenth of its span keeping its ticks 21.6 pixels
% apart.
%=============================================================================
data = [1 2 3; 4 5 6; 2 8 1; 7 3 9];
% [figure height, Position(2), Position(4), FontSize]
expected = [420 0.11 0.815 10; 300 0.11 0.815 10; 280 0.11071 0.81429 10; ...
  250 0.1168 0.8082 9.5; 220 0.12909 0.79591 9; 200 0.142 0.783 9; ...
  160 0.16 0.765 8.5];
for k = 1:size(expected, 1)
  f = figure('Visible', 'off', 'Position', [100 100 560 expected(k, 1)]);
  h = parallelplot(f, data);
  drawnow();
  assert_isapprox(h.Position, [0.13 expected(k, 2) 0.775 expected(k, 3)], 1e-4);
  assert_isequal(h.FontSize, expected(k, 4));
  delete(f);
end
%=============================================================================
% a given FontSize holds; [FontSize, bottom margin in pixels] at 150 pixels
expected = [6 21.267; 8 24.8; 10 31.0; 12 33.533; 14 38.067; 20 48.667];
for k = 1:size(expected, 1)
  f = figure('Visible', 'off', 'Position', [100 100 560 150]);
  h = parallelplot(f, data, 'FontSize', expected(k, 1));
  drawnow();
  assert_isequal(h.FontSize, expected(k, 1));
  assert_isapprox(h.Position(2) * 150, expected(k, 2), 1e-3);
  % the top keeps its 'loose' margin
  assert_isapprox((1 - h.Position(2) - h.Position(4)) * 150, 11.25, 1e-3);
  delete(f);
end
%=============================================================================
% a title takes room above, a coordinate label below
f = figure('Visible', 'off', 'Position', [100 100 560 150]);
h = parallelplot(f, data, 'FontSize', 10, 'Title', 'T');
drawnow();
assert_isapprox((1 - h.Position(2) - h.Position(4)) * 150, 30.333, 1e-3);
h.FontSize = 14;
h.CoordinateLabel = 'C';
drawnow();
assert_isapprox(h.Position(2) * 150, 62.4, 1e-3);
assert_isapprox((1 - h.Position(2) - h.Position(4)) * 150, 38.8, 1e-3);
delete(f);
%=============================================================================
% the chart follows a resize of its figure
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
h = parallelplot(f, data);
drawnow();
f.Position = [100 100 560 200];
drawnow();
assert_isapprox(h.Position, [0.13 0.142 0.775 0.783], 1e-4);
delete(f);
%=============================================================================
% coordinate ticks: [figure height, labels of the third coordinate, labels of the first]
% a label closer to the top or bottom of the axes than half a line of text is left out
expected = {200, [2 4 6 8], 1:6; 300, 1:9, 1:7; 600, 1:9, 1:7};
for k = 1:size(expected, 1)
  f = figure('Visible', 'off', 'Position', [100 100 560 expected{k, 1}]);
  h = parallelplot(f, data);
  ticks = h.UserData.TickHandles;
  ticks = ticks(strcmp(get(ticks, 'Type'), 'text'));
  positions = reshape(cell2mat(get(ticks, 'Position')), [], 3);
  labels = get(ticks(positions(:, 1) > 3), 'String');
  assert_isequal(str2double(labels(:)'), expected{k, 2});
  % the first coordinate keeps steps of 1
  labels = get(ticks(positions(:, 1) < 1), 'String');
  assert_isequal(str2double(labels(:)'), expected{k, 3});
  delete(f);
end
%=============================================================================
% the chart sits in a white axes whose x ruler is the baseline; the lines keep a
% twentieth of their extent above and below
f = figure('Visible', 'off', 'Position', [100 100 560 200]);
h = parallelplot(f, data, 'CoordinateLabel', 'Coord', 'Title', 'Title', 'Jitter', 0);
ax = hostAxes(h);
assert_isequal(ax.Color, [1 1 1]);
assert_isequal(ax.XColor, [33 33 33] / 255);
assert_isequal(char(ax.YAxis.Visible), 'off');
assert_isapprox(ax.YLim, [-0.05 1.05], 1e-12);
assert_isequal(ax.XTickLabel(:)', {'1', '2', '3'});
% the rulers take their ticks for the box laid without the label and the title
assert_istrue(abs(h.CoordinateRulerLength(1) - 157) < 1);
ticks = h.UserData.TickHandles;
ticks = ticks(strcmp(get(ticks, 'Type'), 'line'));
xs = reshape(cell2mat(get(ticks, 'XData')), [], 2);
ys = reshape(cell2mat(get(ticks, 'YData')), [], 2);
% second coordinate, limits [2 8]: steps of 1 inside the box
assert_isapprox(sort(ys(xs(:, 1) == 2, 1))' * 6 + 2, 2:8, 1e-9);
% third coordinate, limits [1 9]: steps of 2
assert_isapprox(sort(ys(xs(:, 1) == 3, 1))' * 8 + 1, 2:2:8, 1e-9);
% ticks point into the chart
assert_istrue(all(xs(xs(:, 1) == 1, 2) > 1));
assert_istrue(all(xs(xs(:, 1) == 3, 2) < 3));
delete(f);
%=============================================================================
% the labels of the left half of the coordinates stand on their left, the others on
% their right, their ticks pointing into the chart
X = magic(5) * 7.3;
f = figure('Visible', 'off', 'Position', [100 100 700 420]);
h = parallelplot(f, X);
drawnow();
[texts, lines] = tickObjects(h);
for k = 1:5
  places = textPlaces(texts, k);
  ends = lineEnds(lines, k);
  if k <= 3
    assert_istrue(all(places < k));
    assert_istrue(all(ends > k));
  else
    assert_istrue(all(places > k));
    assert_istrue(all(ends < k));
  end
end
% a label closer to the top or bottom of the axes than half a line of text is left
% out, its tick kept: 180 on the second coordinate
assert_isequal(numel(findTexts(texts, '180', 1, 2)), 0);
assert_istrue(numel(lineEnds(lines, 2)) > numel(textPlaces(texts, 2)));
delete(f);
%=============================================================================
% the rulers choose their ticks with the font that follows the figure, whatever the
% FontSize given to the chart
f = figure('Visible', 'off', 'Position', [100 100 700 264]);
h = parallelplot(f, X);
drawnow();
[~, autoLines] = tickObjects(h);
f2 = figure('Visible', 'off', 'Position', [100 100 700 264]);
h2 = parallelplot(f2, X, 'FontSize', 14);
drawnow();
[texts, lines] = tickObjects(h2);
assert_isequal(numel(lines), numel(autoLines));
assert_isequal(numel(lineEnds(lines, 3)), 10);
assert_isequal(texts(1).FontSize, 14);
delete(f);
delete(f2);
%=============================================================================
% a resized figure draws the rulers again: ticks and labels are those of a chart
% drawn at the new size
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
h = parallelplot(f, X, 'GroupData', [1; 2; 1; 2; 3]);
drawnow();
f.Position = [100 100 330 240];
drawnow();
f2 = figure('Visible', 'off', 'Position', [100 100 330 240]);
h2 = parallelplot(f2, X, 'GroupData', [1; 2; 1; 2; 3]);
drawnow();
[texts, lines] = tickObjects(h);
[texts2, lines2] = tickObjects(h2);
assert_isequal(h.FontSize, h2.FontSize);
assert_isequal(get(texts, {'String'}), get(texts2, {'String'}));
assert_isapprox(cell2mat(get(texts, {'Position'})), cell2mat(get(texts2, {'Position'})), 1e-9);
assert_isapprox(cell2mat(get(lines, {'XData'})), cell2mat(get(lines2, {'XData'})), 1e-9);
assert_isequal(unique(cell2mat(get(texts, {'FontSize'}))), h2.FontSize);
delete(f);
delete(f2);
%=============================================================================
function ax = hostAxes(h)
  % the axes that draws the chart, kept in the chart state
  state = h.UserData;
  ax = state.Axes;
end
%=============================================================================
function [texts, lines] = tickObjects(h)
  % the tick labels and the tick marks of the coordinates
  handles = h.UserData.TickHandles;
  types = get(handles, {'Type'});
  texts = handles(strcmp(types, 'text'));
  lines = handles(strcmp(types, 'line'));
end
%=============================================================================
function x = textPlaces(texts, k)
  % x of the labels of the coordinate k, which stand within half a coordinate of it
  positions = reshape(cell2mat(get(texts, {'Position'})), [], 3);
  x = positions(abs(positions(:, 1) - k) < 0.5, 1);
end
%=============================================================================
function x = lineEnds(lines, k)
  % inner ends of the tick marks of the coordinate k
  data = reshape(cell2mat(get(lines, {'XData'})), [], 2);
  x = data(data(:, 1) == k, 2);
end
%=============================================================================
function found = findTexts(texts, str, low, high)
  % labels reading str whose x is between low and high
  found = texts(strcmp(get(texts, {'String'}), str));
  if ~isempty(found)
    positions = reshape(cell2mat(get(found, {'Position'})), [], 3);
    found = found(positions(:, 1) > low & positions(:, 1) < high);
  end
end
%=============================================================================
