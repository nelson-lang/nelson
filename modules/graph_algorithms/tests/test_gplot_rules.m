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
A = [0 1 1 0; 1 0 1 1; 1 1 0 1; 0 1 1 0];
xy = [0 0; 1 1; 1 -1; 2 0];
X_REF = [1; 0; NaN; 0; 1; NaN; 1; 0; NaN; 1; 1; NaN; 0; 1; NaN; ...
  1; 1; NaN; 2; 1; NaN; 2; 1; NaN; 1; 2; NaN; 1; 2; NaN];
Y_REF = [1; 0; NaN; 0; 1; NaN; -1; 0; NaN; -1; 1; NaN; 0; -1; NaN; ...
  1; -1; NaN; 0; 1; NaN; 0; -1; NaN; 1; 0; NaN; -1; 0; NaN];
f = figure('Visible', 'off');
%=============================================================================
% a displayed call (no semicolon) plots and also returns X in ans
clear ans
gplot(A, xy, '-o')
asserts.isequal(ans, X_REF);
h = findobj(gca(), 'Type', 'line');
asserts.isequal(numel(h), 1);
asserts.isequal(h.XData(:), X_REF);
asserts.isequal(h.YData(:), Y_REF);
asserts.isequal(h.LineStyle, '-');
asserts.isequal(h.Marker, 'o');
asserts.isequal(gca().XLim, [0 2]);
asserts.isequal(gca().YLim, [-1 1]);
%=============================================================================
% a quiet call plots too
clf(f);
gplot(A, xy);
h = findobj(gca(), 'Type', 'line');
asserts.isequal(numel(h), 1);
asserts.isequal(h.Marker, 'none');
%=============================================================================
% with outputs, nothing is plotted
clf(f);
X1 = gplot(A, xy);
asserts.isequal(X1, X_REF);
asserts.isequal(numel(f.Children), 0);
[X, Y] = gplot(A, xy);
asserts.isequal(X, X_REF);
asserts.isequal(Y, Y_REF);
asserts.isequal(numel(f.Children), 0);
%=============================================================================
% a graph without edges draws nothing and keeps what the axes hold
[X, Y] = gplot(zeros(3), [0 0; 1 0; 2 1]);
asserts.isequal(size(X), [0 1]);
asserts.isequal(size(Y), [0 1]);
gplot(zeros(3), [0 0; 1 0; 2 1]);
asserts.isequal(numel(f.Children), 0);
plot(1:3);
gplot(zeros(3), [0 0; 1 0; 2 1]);
h = findobj(gca(), 'Type', 'line');
asserts.isequal(numel(h), 1);
asserts.isequal(h.XData, [1 2 3]);
%=============================================================================
% hold keeps the existing lines
clf(f);
hold on
plot(1:3);
gplot(A, xy);
hold off
asserts.isequal(numel(findobj(gca(), 'Type', 'line')), 2);
%=============================================================================
% A may be sparse, logical, weighted or not square; xy may have more rows
[X, Y] = gplot(sparse(A), [xy, ones(4, 1)]);
asserts.isequal(X, X_REF);
[X, Y] = gplot(logical(A), xy);
asserts.isequal(X, X_REF);
[X, Y] = gplot([0 2 0; 2 0 -1; 0 -1 0], [0 0; 1 0; 2 1]);
asserts.isequal(X, [1; 0; NaN; 0; 1; NaN; 2; 1; NaN; 1; 2; NaN]);
[X, Y] = gplot([0 1 1; 1 0 1], xy);
asserts.isequal(X, [1; 0; NaN; 0; 1; NaN; 0; 1; NaN; 1; 1; NaN]);
asserts.isequal(Y, [1; 0; NaN; 0; 1; NaN; 0; -1; NaN; 1; -1; NaN]);
[X, Y] = gplot([0 1 0 0 0; 1 0 0 0 0; zeros(3, 5)], [0 0; 1 1]);
asserts.isequal(X, [1; 0; NaN; 0; 1; NaN]);
[X, Y] = gplot([0 1 0; 0 0 1; 0 0 0], [0 0; 1 0; 2 1]);
asserts.isequal(X, [0; 1; NaN; 1; 2; NaN]);
asserts.isequal(Y, [0; 0; NaN; 0; 1; NaN]);
[X, Y] = gplot(eye(2), [0 0; 1 1]);
asserts.isequal(X, [0; 0; NaN; 1; 1; NaN]);
%=============================================================================
% output class: single stays single, integers and logical become double
[X, Y] = gplot(A, single(xy));
asserts.isequal(class(X), 'single');
[X, Y] = gplot(A, int8(xy));
asserts.isequal(class(X), 'double');
asserts.isequal(X, X_REF);
[X, Y] = gplot(true(2), logical([0 0; 1 1]));
asserts.isequal(class(X), 'double');
[X, Y] = gplot(A, xy + 1i);
asserts.isequal(X(1:3), [1 - 1i; 0 - 1i; NaN]);
%=============================================================================
clf(f);
gplot(A, xy, 'g--x');
h = findobj(gca(), 'Type', 'line');
asserts.isequal(h.LineStyle, '--');
asserts.isequal(h.Marker, 'x');
asserts.isequal(h.Color, [0 1 0]);
%=============================================================================
msg = _('xy must be a numeric matrix with at least two columns and a row for each node.');
asserts.checkerror('gplot(A, xy(1:3, :))', msg, 'Nelson:graph_algorithms:invalidCoordinates');
asserts.checkerror('gplot(A, xy(:, 1))', msg, 'Nelson:graph_algorithms:invalidCoordinates');
asserts.checkerror('gplot(A, ''abcd'')', msg, 'Nelson:graph_algorithms:invalidCoordinates');
asserts.checkerror('gplot({1}, xy)', _('A must be a numeric or logical matrix.'), ...
  'Nelson:graph_algorithms:invalidMatrix');
asserts.checkerror('gplot(A)', _('Not enough input arguments.'));
asserts.checkerror('gplot(A, xy, ''LineWidth'', 2)', _('Too many input arguments.'));
asserts.checkerror('[X, Y, Z] = gplot(A, xy)', _('Too many output arguments.'));
close(f);
%=============================================================================
