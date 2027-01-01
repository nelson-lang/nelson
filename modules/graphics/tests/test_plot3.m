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
f = figure();
t = 0:pi / 50:10 * pi;
L = plot3(sin(t), cos(t), t);
axis square
grid on
asserts.istrue(isgraphics(L, 'line'));
P = properties(L);
REF = {'BeingDeleted';
  'BusyAction';
  'Children';
  'Color';
  'CreateFcn';
  'DeleteFcn';
  'DisplayName';
  'Interruptible';
  'LineStyle';
  'LineWidth';
  'Marker';
  'MarkerEdgeColor';
  'MarkerFaceColor';
  'MarkerSize';
  'Parent';
  'Tag';
  'Type';
  'UserData';
  'Visible';
  'XData';
  'XDataMode';
  'YData';
  'ZData'};
asserts.istrue(all(ismember(REF, P)));
%=============================================================================
% abbreviated property names are accepted after a LineSpec
g = figure('Visible', 'off');
x = (1:5)';
h = plot3(x, x, x, 'ro', 'markers', 10, 'linew', 3);
asserts.isapprox(h.MarkerSize, 10, 1e-12);
asserts.isapprox(h.LineWidth, 3, 1e-12);
% a LineSpec that also abbreviates a property stays positional
h2 = plot3(x, x, x, 'm', 'linew', 2);
asserts.isequal(h2.Color, [1 0 1]);
asserts.isapprox(h2.LineWidth, 2, 1e-12);
close(g);
%=============================================================================
% vectors mixed with a matrix: one line per column
g = figure('Visible', 'off');
Z = magic(3);
h = plot3([1;2;3], [4;5;6], Z);
asserts.isequal(numel(h), 3);
for k = 1:3
  asserts.isequal(h(k).XData, [1 2 3]);
  asserts.isequal(h(k).YData, [4 5 6]);
  asserts.isequal(h(k).ZData, Z(:, k)');
end
% row vectors, with a matrix that is not square
Z = [1 2; 3 4; 5 6];
h = plot3([1 2 3], [4 5 6], Z);
asserts.isequal(numel(h), 2);
for k = 1:2
  asserts.isequal(h(k).XData, [1 2 3]);
  asserts.isequal(h(k).YData, [4 5 6]);
  asserts.isequal(h(k).ZData, Z(:, k)');
end
% two matrices and one vector
X = [1 2; 3 4; 5 6];
h = plot3(X, [4 5 6], Z);
asserts.isequal(numel(h), 2);
for k = 1:2
  asserts.isequal(h(k).XData, X(:, k)');
  asserts.isequal(h(k).YData, [4 5 6]);
  asserts.isequal(h(k).ZData, Z(:, k)');
end
% vectors that match the columns: one line per row
Z = [7 8 9; 10 11 12];
h = plot3([1 2 3], [4; 5; 6], Z);
asserts.isequal(numel(h), 2);
for k = 1:2
  asserts.isequal(h(k).XData, [1 2 3]);
  asserts.isequal(h(k).YData, [4 5 6]);
  asserts.isequal(h(k).ZData, Z(k, :));
end
X = [1 2 3; 4 5 6; 7 8 9; 10 11 12];
Y = X + 20;
h = plot3(X, Y, [1 2 3]);
asserts.isequal(numel(h), 4);
for k = 1:4
  asserts.isequal(h(k).XData, X(k, :));
  asserts.isequal(h(k).YData, Y(k, :));
  asserts.isequal(h(k).ZData, [1 2 3]);
end
% matrices of different sizes
asserts.checkerror('plot3([1;2;3], magic(3), ones(3, 2))', ...
  'Wrong size for input arguments: vectors with same size expected.', 'Nelson:plot3:invalidInputArguments');
close(g);
%=============================================================================
