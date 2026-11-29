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
% The plot box of a subplot shrinks when its decorations pass the margins of its grid cell.
%=============================================================================
% plain grid: the default cells
f = figure('Visible', 'off', 'Position', [50 50 560 420]);
for k = 1:4
  ax(k) = subplot(4, 1, k);
  plot(ax(k), [0 1], [0 1]);
end
drawnow();
for k = 1:4
  assert_isapprox(ax(k).Position(4) * 420, 66.25, 1e-3);
end
close(f);
%=============================================================================
% a title takes more than the top margin of a row of four
f = figure('Visible', 'off', 'Position', [50 50 560 420]);
for k = 1:4
  ax(k) = subplot(4, 1, k);
  plot(ax(k), [0 1], [0 1]);
  title(ax(k), 'T');
end
drawnow();
bottoms = [322.25 230.25 138.25 46.2];
for k = 1:4
  assert_istrue(abs(ax(k).Position(4) * 420 - 59.5) < 0.3);
  assert_istrue(abs(ax(k).Position(2) * 420 - bottoms(k)) < 0.3);
end
close(f);
%=============================================================================
% larger tick labels and a label under the plot box raise its bottom
f = figure('Visible', 'off', 'Position', [50 50 560 420]);
clear ax
for k = 1:4
  ax(k) = subplot(2, 2, k);
  plot(ax(k), [0 1], [0 1]);
  set(ax(k), 'FontSize', 16);
  xlabel(ax(k), 'x');
end
drawnow();
assert_istrue(abs(ax(3).Position(2) * 420 - 68.6) < 0.5);
assert_istrue(abs(ax(3).Position(4) * 420 - 120.8) < 0.5);
assert_istrue(abs(ax(1).Position(2) * 420 - 267.7) < 0.5);
assert_istrue(abs(ax(3).Position(1) * 560 - 72.8) < 0.05);
assert_istrue(abs(ax(3).Position(3) * 560 - 187.4) < 0.05);
close(f);
%=============================================================================
% a label of three lines pushes the left side of the plot box
f = figure('Visible', 'off', 'Position', [50 50 560 420]);
clear ax
for k = 1:2
  ax(k) = subplot(1, 2, k);
  plot(ax(k), [0 1], [0 1]);
  ylabel(ax(k), {'a', 'b', 'c'});
end
drawnow();
shrink = 187.4 - ax(1).Position(3) * 560;
assert_istrue(shrink > 19 && shrink < 21.5);
assert_istrue(abs(ax(1).Position(1) * 560 - 72.8 - shrink) < 0.05);
close(f);
%=============================================================================
% the cell that is already filled is returned, not created again
f = figure('Visible', 'off');
a1 = subplot(2, 2, 3);
a2 = subplot(2, 2, 3);
assert_istrue(isequal(a1, a2));
plot(a1, 1:3);
a3 = subplot(2, 2, 3);
assert_istrue(isequal(a1, a3));
assert_isequal(numel(findobj(f, 'Type', 'axes')), 1);
close(f);
