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
% Indexed assignment keeps a graphics array's concrete class while all
% elements share it, and falls back to Graphics when they differ or a gap
% contains a placeholder.
%=============================================================================
close all
f = figure('Visible', 'off');
hold on
p = plot(1:3);
q = plot(1:4);
r = plot(1:5);
t = text(1, 1, 'a');
t2 = text(2, 2, 'b');
LINE = 'nelson.graphics.chart.primitive.Line';
TEXT = 'nelson.graphics.primitive.Text';
GRAPHICS = 'nelson.graphics.Graphics';
PLACEHOLDER = 'nelson.graphics.GraphicsPlaceholder';
%=============================================================================
% growth by one element
g = gobjects(0);
g(end + 1) = p;
assert_isequal(class(g), LINE);
assert_isequal(size(g), [1 1]);
g(end + 1) = q;
assert_isequal(class(g), LINE);
g(end + 1) = t;
assert_isequal(class(g), GRAPHICS);
assert_isequal(size(g), [1 3]);
%=============================================================================
g = p;
g(2) = q;
assert_isequal(class(g), LINE);
g = gobjects(0, 1);
g(end + 1, 1) = p;
g(end + 1, 1) = q;
assert_isequal(class(g), LINE);
assert_isequal(size(g), [2 1]);
g = [p; r];
g(end + 1, 1) = r;
assert_isequal(class(g), LINE);
g = [p, r];
g(1, end + 1) = r;
assert_isequal(class(g), LINE);
assert_isequal(size(g), [1 3]);
s = struct();
s.h = p;
s.h(end + 1) = q;
assert_isequal(class(s.h), LINE);
c = {p};
c{1}(end + 1) = q;
assert_isequal(class(c{1}), LINE);
%=============================================================================
% overwriting an element recomputes the class from every element
g = [p; t];
g(2) = q;
assert_isequal(class(g), LINE);
g = [p; q];
g(2) = t;
assert_isequal(class(g), GRAPHICS);
g(2) = q;
assert_isequal(class(g), LINE);
g = [p; t];
g(2, 1) = p;
assert_isequal(class(g), LINE);
g = [p; t];
g([2 1]) = [r; p];
assert_isequal(class(g), LINE);
g = [p; t; r];
g([3 1]) = [t; t2];
assert_isequal(class(g), TEXT);
g = [p; q];
g(1:2) = [t; t2];
assert_isequal(class(g), TEXT);
g = [p; q];
g(1) = gobjects(1);
assert_isequal(class(g), GRAPHICS);
%=============================================================================
% preallocated placeholders
g = gobjects(2, 1);
g(1) = p;
assert_isequal(class(g), GRAPHICS);
g(2) = q;
assert_isequal(class(g), LINE);
g = gobjects(2, 1);
g(:) = p;
assert_isequal(class(g), LINE);
g = gobjects(5, 1);
for k = 1:5
  g(k) = p;
end
assert_isequal(class(g), LINE);
%=============================================================================
% two-dimensional assignments
g = [p, r; r, p];
g(3, :) = [p, r];
assert_isequal(class(g), LINE);
assert_isequal(size(g), [3 2]);
g = [p, r; r, p];
g(:, :) = t;
assert_isequal(class(g), TEXT);
g = [p, r; r, p];
g(1, 1) = t;
assert_isequal(class(g), GRAPHICS);
g = [p; q];
g(:, 2) = [q; p];
assert_isequal(class(g), LINE);
assert_isequal(size(g), [2 2]);
%=============================================================================
% gaps
g = p;
g(3) = q;
assert_isequal(class(g), GRAPHICS);
assert_isfalse(isequal(g(2), p) || isequal(g(2), q));
assert_isequal(class(g(2)), PLACEHOLDER);
assert_isequal(isgraphics(g), [true false true]);
assert_istrue(isequal(g(2), gobjects(1)));
assert_isfalse(isequal(g(2), f));
delete(g(2));
assert_istrue(isvalid(f));
assert_istrue(isvalid(p));
g = [q; q];
g(4) = q;
assert_isequal(isgraphics(g), [true; true; false; true]);
assert_isequal(class(g(3)), PLACEHOLDER);
g = gobjects(0);
g(2, 2) = q;
assert_isequal(isgraphics(g), [false false; false true]);
g = gobjects(0);
g(2) = p;
assert_isequal(class(g), GRAPHICS);
g = gobjects(0);
g(3) = gobjects(1);
assert_isequal(class(g), PLACEHOLDER);
g = gobjects(2, 1);
g(4) = gobjects(1);
assert_isequal(class(g), PLACEHOLDER);
g = p;
g(2, 2) = q;
assert_isequal(class(g), GRAPHICS);
assert_isequal(size(g), [2 2]);
g = [p; r];
g(end + 2, 1) = r;
assert_isequal(class(g), GRAPHICS);
g = [p, r; r, p];
g(3, 1) = p;
assert_isequal(class(g), GRAPHICS);
%=============================================================================
% a typed empty array takes the class of what it receives
L = plot([], []);
L(end + 1) = p;
assert_isequal(class(L), LINE);
L = plot([], []);
L(end + 1) = t;
assert_isequal(class(L), TEXT);
L = plot([], []);
L(2) = p;
assert_isequal(class(L), GRAPHICS);
%=============================================================================
% a deleted element keeps its class
d = [p; q];
delete(q);
d(end + 1) = r;
assert_isequal(class(d), LINE);
%=============================================================================
% arrayfun builds its result element by element
h = arrayfun(@(k) plot(1:k), 1:3);
assert_isequal(class(h), LINE);
assert_isequal(size(h), [1 3]);
%=============================================================================
% a long growth keeps the class, the copies and the new elements apart
h = gobjects(0);
for k = 1:50
  h(end + 1) = p;
end
assert_isequal(class(h), LINE);
assert_isequal(size(h), [1 50]);
h2 = h;
h(end + 1) = t;
assert_isequal(size(h2), [1 50]);
assert_isequal(class(h2), LINE);
assert_isequal(class(h), GRAPHICS);
h = gobjects(0);
for k = 1:5
  h(end + 1) = p;
end
h(7) = p;
assert_isequal(size(h), [1 7]);
assert_isfalse(isequal(h(6), p));
assert_isfalse(isgraphics(h(6)));
assert_istrue(isequal(h(7), p));
h(7) = [];
h(9) = p;
assert_isequal(isgraphics(h(6:9)), [false false false true]);
assert_istrue(isequal(h(9), p));
%=============================================================================
close(f);
%=============================================================================
