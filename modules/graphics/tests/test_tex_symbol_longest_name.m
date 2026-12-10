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
% A TeX command takes the longest symbol name after its backslash: \int is an
% integral and \inx an element sign followed by x. The widths, in pixels for a
% 14 point text, are those the reference gives: a marked-up text is laid out at
% a whole pixel size, with half an em per space and the math spacing of the
% symbols.
%=============================================================================
f = figure('Visible', 'off');
ax = axes('Parent', f);
cases = {'a\int b', 48.31; 'a\inx b', 67.98; 'a\infty b', 48.48; ...
  'a\alphabet b', 72.20; 'a\times b', 50.27; 'a\rightarrow b', 59.20; ...
  'a\circ b', 42.55; 'a\o b', 46.55; 'a\sim b', 53.22; 'a\prime b', 38.50; ...
  'a\mu b', 46.30};
for k = 1:size(cases, 1)
  t = text(ax, 0.1, 0.5, cases{k, 1}, 'Interpreter', 'tex', 'FontSize', 14, 'Units', 'pixels');
  asserts.isapprox(t.Extent(3), cases{k, 2}, 0, 1);
  delete(t);
end
%=============================================================================
% A command the interpreter does not know: the string is drawn as it is.
t = text(ax, 0.1, 0.5, 'a\foo b', 'Interpreter', 'tex', 'FontSize', 14, 'Units', 'pixels');
n = text(ax, 0.1, 0.5, 'a\foo b', 'Interpreter', 'none', 'FontSize', 14, 'Units', 'pixels');
assert_isequal(t.Extent, n.Extent);
close(f);
%=============================================================================
