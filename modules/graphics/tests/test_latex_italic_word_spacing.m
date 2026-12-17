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
% Latin italic letters side by side are set as a word: no italic correction between
% them nor after the last one, room for the ink of the first one on its left; a letter
% alone keeps its correction. Widths at 20 points, in pixels, with the bundled font.
expected = {'$f$', 23.18; '$a$', 18.51; '$H$', 28.31; '$fa$', 26.40; '$af$', 25.85; ...
  '$ff$', 20.40; '$fff$', 27.90; '$HH$', 44.73; '$HHH$', 63.79; '$Hf$', 33.00; ...
  '$aH$', 37.57; '$f($', 31.98; '$f+a$', 66.22; '$f^2$', 32.42; '$f_i$', 17.76; ...
  '$\alpha\beta\gamma$', 45.37; '$1\ 1$', 45.28; '$1\ \ 1$', 58.88; '$1~1$', 37.28};
f = figure('Visible', 'off', 'Position', [100 100 800 400]);
ax = axes(f, 'Units', 'pixels', 'Position', [0 0 800 400], 'Visible', 'off');
for k = 1:size(expected, 1)
  t = text(ax, 0.1, 0.5, expected{k, 1}, 'Interpreter', 'latex', 'FontSize', 20, 'Units', 'pixels');
  if ispc()
    asserts.isapprox(t.Extent(3), expected{k, 2}, 0, 2.2);
  else
    asserts.istrue(isfinite(t.Extent(3)) && t.Extent(3) > 0);
  end
  delete(t);
end
% a word is narrower than its letters set one by one
t1 = text(ax, 0.1, 0.5, '$fff$', 'Interpreter', 'latex', 'FontSize', 20, 'Units', 'pixels');
t2 = text(ax, 0.1, 0.5, '${f}{f}{f}$', 'Interpreter', 'latex', 'FontSize', 20, 'Units', 'pixels');
asserts.istrue(t1.Extent(3) < t2.Extent(3) - 10);
close(f);
%=============================================================================
