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
t = text(1, 1, 'a');
LINE = class(p);
TEXT = class(t);
GRAPHICS = 'nelson.graphics.Graphics';
PLACEHOLDER = 'nelson.graphics.GraphicsPlaceholder';
%=============================================================================
g = gobjects(0);
g(end + 1) = p;
asserts.isequal(class(g), LINE);
g(end + 1) = q;
asserts.isequal(class(g), LINE);
g(end + 1) = t;
asserts.isequal(class(g), GRAPHICS);
asserts.isequal(size(g), [1 3]);
%=============================================================================
g = gobjects(2, 1);
g(1) = p;
asserts.isequal(class(g), GRAPHICS);
g(2) = q;
asserts.isequal(class(g), LINE);
g(:) = t;
asserts.isequal(class(g), TEXT);
%=============================================================================
g = [p; t];
g(2) = q;
asserts.isequal(class(g), LINE);
g = [p; q];
g(2) = t;
asserts.isequal(class(g), GRAPHICS);
g(2) = q;
asserts.isequal(class(g), LINE);
%=============================================================================
g = p;
g(3) = q;
asserts.isequal(class(g), GRAPHICS);
asserts.isequal(class(g(2)), PLACEHOLDER);
asserts.isequal(isgraphics(g), [true false true]);
g(2) = q;
asserts.isequal(class(g), LINE);
%=============================================================================
g = [p, q; q, p];
g(3, :) = [p, q];
asserts.isequal(class(g), LINE);
asserts.isequal(size(g), [3 2]);
g(1, 1) = t;
asserts.isequal(class(g), GRAPHICS);
%=============================================================================
h = gobjects(0);
for k = 1:12
  h(end + 1) = p;
end
asserts.isequal(class(h), LINE);
asserts.isequal(size(h), [1 12]);
h2 = h;
h(end + 1) = t;
asserts.isequal(class(h2), LINE);
asserts.isequal(class(h), GRAPHICS);
%=============================================================================
close(f);
%=============================================================================
