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
% Limits a few ulps apart: the automatic ticks are distinct, increasing and inside the limits.
f = figure('Visible', 'off');
ax = axes(f);
line(ax, [0 10], [0 10]);
ax.YLim = [0 10];
ax.XLim = [5-5e-16 5+5e-16];
drawnow();
assert_isequal(ax.XTick, [5-eps(4) 5 5+eps(5)]);
assert_isequal(numel(ax.XTickLabel), 3);
close(f);
%=============================================================================
f = figure('Visible', 'off');
centers = [5 -7 1e6];
for c = centers
  for n = 1:4
    hi = c;
    for k = 1:n
      hi = hi + eps(hi);
    end
    for kind = 1:2
      clf(f);
      ax = axes(f);
      if kind == 1
        line(ax, [c-1 c+1], [0 1]);
      else
        scatter(ax, [c-1 c c+1], [0 1 2]);
      end
      ax.XLim = [c hi];
      ax.YLim = [c hi];
      drawnow();
      assert_isequal(ax.XLim, [c hi]);
      expected = repmat(c, 1, n + 1);
      for k = 2:n + 1
        expected(k) = expected(k - 1) + eps(expected(k - 1));
      end
      assert_isequal(ax.XTick, expected);
      assert_isequal(ax.YTick, expected);
      assert_isequal(numel(ax.XTickLabel), n + 1);
      minorTicks = ax.XAxis.MinorTickValues;
      assert_istrue(all(minorTicks >= c & minorTicks <= hi));
      assert_istrue(all(diff(minorTicks) > 0));
    end
  end
end
close(f);
%=============================================================================
