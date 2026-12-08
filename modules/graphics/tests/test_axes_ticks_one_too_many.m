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
skip_if_screen_scaled();
% Limits with both ends on a tick show one tick more than what fits, when the last tick
% lands on the upper limit without rounding and no coarser step nearly reaches both ends.
%=============================================================================
% {figure height, limits, ticks}
cases = { ...
  258, [0 18], 0:2:18; ...
  258, [0 1.8], 0:0.2:1.6; ...
  258, [0 16], 0:2:16; ...
  233, [0 16], [0 5 10 15]; ...
  233, [1 9], 1:9; ...
  233, [4 20], [5 10 15 20]; ...
  233, [0 18], [0 5 10 15]; ...
  280, [0 18000], 0:2000:18000; ...
  280, [0 1.8e-5], [0 5e-6 1e-5 1.5e-5]; ...
  300, [0 1.8], 0:0.2:1.8};
for k = 1:size(cases, 1)
  f = figure('Visible', 'off', 'Position', [50 50 420 cases{k, 1}]);
  ax = axes('Parent', f);
  plot(ax, [0 1], [0 1]);
  set(ax, 'YLim', cases{k, 2});
  drawnow();
  expected = cases{k, 3};
  assert_isequal(numel(ax.YTick), numel(expected));
  assert_isapprox(ax.YTick, expected, 1e-9);
  close(f);
end
