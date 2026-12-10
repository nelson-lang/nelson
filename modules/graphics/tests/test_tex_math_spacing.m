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
% A marked-up text keeps the math spacing of TeX around its symbols: a medium
% space around a binary operator, a thick one around a relation, a thin one
% next to \int and \ldots. A binary operator with no operand before it is an
% ordinary symbol, nothing goes before a space, a modifier starts the spacing
% again, and super and subscripts have no medium or thick space. Widths in
% pixels of a 14 point text, as the reference lays them out.
%=============================================================================
f = figure('Visible', 'off');
ax = axes('Parent', f);
cases = {'{}\leq', 19.48; '\leq', 14.22; 'x\leq', 28.98; '\leq x', 33.72; ...
  'x\times', 28.61; '\times x', 34.39; 'x\leq\geq x', 58.92; ...
  'x\times\times x', 63.44; 'x\leq\times x', 64.86; 'x\times\leq x', 63.81; ...
  'x \leq x', 58.48; 'x{\leq}x', 43.75; 'x\leq{}x', 43.75; ...
  'x^{x\leq x}', 40.91; 'x\int x', 46.16; 'x\int\int x', 59.53; ...
  'x\ldots x', 54.94; 'x\bf\leq x', 44.30; '(\times)', 35.98; ...
  'x\pm x', 47.44; 'x \pm x', 57.44; '-\pm', 24.77; '\alpha\leq\beta', 47.41};
for k = 1:size(cases, 1)
  t = text(ax, 0.1, 0.5, cases{k, 1}, 'Interpreter', 'tex', 'FontSize', 14, 'Units', 'pixels');
  asserts.isapprox(t.Extent(3), cases{k, 2}, 0, 1);
  delete(t);
end
%=============================================================================
% A subscript and a superscript of the same symbol are stacked.
t1 = text(ax, 0.1, 0.5, 'x^2', 'FontSize', 14, 'Units', 'pixels');
t2 = text(ax, 0.1, 0.5, 'x_2^2', 'FontSize', 14, 'Units', 'pixels');
t3 = text(ax, 0.1, 0.5, 'x^2_2', 'FontSize', 14, 'Units', 'pixels');
asserts.isapprox(t2.Extent(3), t1.Extent(3), 1e-9);
asserts.isapprox(t3.Extent(3), t1.Extent(3), 1e-9);
%=============================================================================
% A text without markup keeps the plain layout, with whole-pixel widths.
t = text(ax, 0.1, 0.5, 'x = x', 'FontSize', 14, 'Units', 'pixels');
n = text(ax, 0.1, 0.5, 'x = x', 'Interpreter', 'none', 'FontSize', 14, 'Units', 'pixels');
assert_isequal(t.Extent, n.Extent);
close(f);
%=============================================================================
