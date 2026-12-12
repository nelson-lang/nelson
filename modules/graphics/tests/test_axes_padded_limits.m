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
% Padded limits add 7 % of the data extent on each side, once: drawing again
% does not pad them further.
x = 0.3:0.1:9.7;
f = figure('Visible', 'off');
ax = axes(f);
plot(ax, x, x);
ax.XLimitMethod = 'padded';
drawnow();
assert_isapprox(ax.XLim, [-0.358 10.358], 1e-10);
assert_isequal(ax.YLim, [0 10]);
ax.YLimitMethod = 'padded';
drawnow();
assert_isapprox([ax.XLim, ax.YLim], [-0.358 10.358 -0.358 10.358], 1e-10);
drawnow();
assert_isapprox([ax.XLim, ax.YLim], [-0.358 10.358 -0.358 10.358], 1e-10);
close(f);
%=============================================================================
f = figure('Visible', 'off');
ax = axes(f);
plot(ax, x, 100 * x);
ax.XLimitMethod = 'padded';
ax.YLimitMethod = 'padded';
drawnow();
assert_isapprox([ax.XLim, ax.YLim], [-0.358 10.358 -35.8 1035.8], 1e-10);
close(f);
%=============================================================================
ranges = {[1 2], [0.5 1], [0 9], [0 1.2], [3 97], [-3 97]};
expected = {[0.93 2.07], [0.465 1.035], [-0.63 9.63], [-0.084 1.284], [-3.58 103.58], [-10 104]};
for k = 1:numel(ranges)
  f = figure('Visible', 'off');
  ax = axes(f);
  plot(ax, ranges{k}, [0 1]);
  ax.XLimitMethod = 'padded';
  drawnow();
  assert_isapprox(ax.XLim, expected{k}, 1e-10);
  close(f);
end
%=============================================================================
