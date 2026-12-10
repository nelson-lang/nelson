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
% \bf, \it, \sl, \rm, \fontname{}, \fontsize{} and \color{} change the font and
% the color of the rest of their group. Widths in pixels of a 14 point text, as
% the reference lays them out.
%=============================================================================
f = figure('Visible', 'off');
ax = axes('Parent', f);
cases = {'a \bf bold b', 96.08; 'a \bfbold b', 86.08; '\bf a \rm b', 54.94; ...
  'a {\bf bold} b', 95.05; 'a \it it b', 65.00; 'a \sl it b', 65.00; ...
  'a \color{red} red b', 82.41; 'a \color[rgb]{1,0,0} b', 44.94; ...
  'a \color[rgb]{1 0 0} b', 44.94; 'a\bf{}b', 25.97; 'a \{b\} c', 67.12; ...
  '\_', 14.36; 'x^{2\bf b} y', 55.31};
for k = 1:size(cases, 1)
  t = text(ax, 0.1, 0.5, cases{k, 1}, 'Interpreter', 'tex', 'FontSize', 14, 'Units', 'pixels');
  asserts.isapprox(t.Extent(3), cases{k, 2}, 0, 1);
  delete(t);
end
%=============================================================================
% \fontsize{n} is not rounded to a whole pixel and is a tenth larger than n
% points of the String; the line is as high as its tallest size, and the size
% ends with the group. Width and height in pixels of a 10 point text.
cases = {'\fontsize{16}{}T', [16.94 26.06]; '\fontsize{16}{}TTTT', [59.92 26.06]; ...
  '\fontsize{6}{}T', [7.98 16.59]; '{\fontsize{16}{}T}x_2', [28.50 26.06]; ...
  'x\fontsize{16}T', [23.44 26.06]; '\fontsize{28}{}T', [27.69 43.66]};
for k = 1:size(cases, 1)
  t = text(ax, 0.1, 0.5, cases{k, 1}, 'FontSize', 10, 'Units', 'pixels');
  asserts.isapprox(t.Extent(3:4), cases{k, 2}, 0, 0.05);
  delete(t);
end
%=============================================================================
% A modifier alone draws nothing: the box keeps its margins and is one em high.
t = text(ax, 0.1, 0.5, '\bf', 'Interpreter', 'tex', 'FontSize', 14, 'Units', 'pixels');
asserts.isapprox(t.Extent(3:4), [3.78 19], 0, 0.1);
delete(t);
%=============================================================================
% Markup the interpreter cannot read is drawn as it is.
bad = {'a \color{nosuch} b', 'a \fontname Courier b', 'a{b', 'a}b', 'a\', '\\', 'a\,b'};
for k = 1:numel(bad)
  t = text(ax, 0.1, 0.5, bad{k}, 'Interpreter', 'tex', 'FontSize', 14, 'Units', 'pixels');
  n = text(ax, 0.1, 0.5, bad{k}, 'Interpreter', 'none', 'FontSize', 14, 'Units', 'pixels');
  assert_isequal(t.Extent, n.Extent);
  delete([t, n]);
end
close(f);
%=============================================================================
% The colors are drawn: red and blue blocks on a white figure.
f = figure('Visible', 'off', 'Color', 'w', 'Position', [100 100 300 120]);
ax = axes(f, 'Position', [0 0 1 1], 'Visible', 'off');
axis(ax, [0 1 0 1]);
blocks = repmat(char(9608), 1, 4);
text(ax, 0.05, 0.7, ['\color{red}', blocks], 'FontSize', 24);
text(ax, 0.05, 0.3, ['\color[rgb]{0 0 1}', blocks, '\color{black}', blocks], 'FontSize', 24);
frame = getframe(f);
img = double(frame.cdata);
red = img(:, :, 1) > 200 & img(:, :, 2) < 60 & img(:, :, 3) < 60;
blue = img(:, :, 3) > 200 & img(:, :, 1) < 60 & img(:, :, 2) < 60;
black = all(img < 60, 3);
assert_istrue(nnz(red) > 300);
assert_istrue(nnz(blue) > 300);
assert_istrue(nnz(black) > 300);
close(f);
%=============================================================================
% Bold text draws more ink than the same text without \bf.
f = figure('Visible', 'off', 'Color', 'w', 'Position', [100 100 300 120]);
ax = axes(f, 'Position', [0 0 1 1], 'Visible', 'off');
axis(ax, [0 1 0 1]);
t = text(ax, 0.05, 0.5, '{}WWWW', 'FontSize', 24);
frame = getframe(f);
plainInk = nnz(all(double(frame.cdata) < 128, 3));
t.String = '\bf WWWW';
frame = getframe(f);
boldInk = nnz(all(double(frame.cdata) < 128, 3));
assert_istrue(boldInk > plainInk);
close(f);
%=============================================================================
