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
% a panel of several variables: label on several lines, legend shown
t = (1:20)';
T = table(t, sin(t / 3), cos(t / 4) * 10, [t, t.^2], 'VariableNames', {'T', 'A', 'B', 'M'});
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
s = stackedplot(T, {{'A', 'B'}, 'T'});
drawnow();
assert_isequal(s.DisplayLabels, {{'A'; 'B'}; 'T'});
assert_isequal(s.DisplayVariables, {{'A', 'B'}, 'T'});
assert_isequal(class(s.DisplayVariables{2}), 'char');
assert_isequal(char(s.AxesProperties(1).LegendVisible), 'on');
assert_isequal(char(s.AxesProperties(2).LegendVisible), 'off');
assert_isequal(char(s.AxesProperties(1).LegendLocation), 'northeast');
assert_isequal(s.AxesProperties(1).LegendLabels, {'A', 'B'});
label = findall(s.Children(1), 'Type', 'text');
assert_isequal(label(1).String, {'A'; 'B'});
%=============================================================================
% the panel legend has the axes font and its lower-left corner at 0.75 of the panel
lg = findall(f, 'Type', 'legend');
assert_isequal(numel(lg), 1);
assert_isequal(lg.FontSize, 8);
box = getpixelposition(lg);
assert_istrue(all(abs(box(1:2) - [399.3 348.96]) < 1));
assert_istrue(all(abs(box(3:4) - [59.8 28.5]) < 3));
%=============================================================================
% resized, the legend keeps its size and follows the panel
f.Position = [100 100 800 420];
drawnow();
drawnow();
resized = getpixelposition(findall(f, 'Type', 'legend'));
assert_istrue(abs(resized(1) - 570) < 1);
assert_istrue(all(abs(resized(3:4) - box(3:4)) < 0.5));
f.Position = [100 100 560 420];
drawnow();
drawnow();
%=============================================================================
% the other locations: 0.05 from the left or bottom edge, 0.40 for the middle
s.AxesProperties(1).LegendLocation = 'southwest';
drawnow();
box = getpixelposition(findall(f, 'Type', 'legend'));
assert_istrue(all(abs(box(1:2) - [95.5 235.47]) < 1));
s.AxesProperties(1).LegendLocation = 'east';
drawnow();
box = getpixelposition(findall(f, 'Type', 'legend'));
assert_istrue(all(abs(box(1:2) - [399.3 292.21]) < 1));
s.AxesProperties(1).LegendLocation = 'south';
drawnow();
box = getpixelposition(findall(f, 'Type', 'legend'));
assert_istrue(all(abs(box(1:2) - [247.4 235.47]) < 1));
s.AxesProperties(1).LegendVisible = 'off';
drawnow();
assert_istrue(isempty(findall(f, 'Type', 'legend')));
%=============================================================================
% a label given as a row of lines is kept as a column
s.DisplayLabels = {{'X', 'Y'}, 'Z'};
assert_isequal(s.DisplayLabels, {{'X'; 'Y'}; 'Z'});
label = findall(s.Children(1), 'Type', 'text');
assert_isequal(label(1).String, {'X'; 'Y'});
close(f);
%=============================================================================
% a variable of several columns: one legend label per column
f = figure('Visible', 'off');
s = stackedplot(T, {'M', 'T'});
assert_isequal(char(s.AxesProperties(1).LegendVisible), 'on');
assert_isequal(s.AxesProperties(1).LegendLabels, {'M 1', 'M 2'});
close(f);
%=============================================================================
% a single line per panel shows no legend
f = figure('Visible', 'off');
x = (1:10)';
s = stackedplot(x, [x, x.^2]);
assert_isequal(char(s.AxesProperties(1).LegendVisible), 'off');
assert_istrue(isempty(findall(f, 'Type', 'legend')));
close(f);
%=============================================================================
% labels of several lines given at creation
f = figure('Visible', 'off');
s = stackedplot(T, {{'A', 'B'}, 'T'}, 'DisplayLabels', {{'P', 'Q'}, 'R'});
assert_isequal(s.DisplayLabels, {{'P'; 'Q'}; 'R'});
close(f);
%=============================================================================
