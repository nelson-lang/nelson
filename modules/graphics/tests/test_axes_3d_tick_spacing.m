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
% The ticks of a 3D ruler fit by the room their labels have on the screen: a ruler
% steeper than 42 degrees needs 1.8 line heights between two ticks upwards (1.83 on a scaled
% screen); a flatter one needs 6 digit widths sideways, or two thirds of that upward room.
%=============================================================================
% {figure size, view, tick counts of [0 k+0.5] for k = 3..10 on the x, y and z rulers}
cases = { ...
  [560 420], [-37.5 30], [4 5 6 4 4 5 5 6; 4 5 3 4 4 5 5 3; 8 5 6 7 4 5 5 6]; ...
  [800 600], [-37.5 30], [8 5 6 7 8 5 5 6; 8 5 6 7 4 5 5 6; 8 10 6 7 8 9 10 6]; ...
  [400 300], [-37.5 60], [4 5 3 4 4 5 5 3; 4 5 6 4 4 5 5 6; 2 3 2 2 2 2 2 3]; ...
  [560 420], [0 0], [8 10 6 7 8 9 10 6; 2 3 2 2 2 2 2 3; 8 10 12 7 8 9 10 11]};
for c = 1:size(cases, 1)
  f = figure('Visible', 'off', 'Position', [50 50 cases{c, 1}]);
  ax = axes('Parent', f);
  plot3(ax, [0 1], [0 1], [0 1]);
  view(ax, cases{c, 2}(1), cases{c, 2}(2));
  set(ax, 'FontSize', 10);
  expected = cases{c, 3};
  if abs(f.DevicePixelRatio - 1) < 1e-9
    % the closer labels of an unscaled screen: z rulers hold more ticks
    if c == 1
      expected(3, 5) = 8;
    elseif c == 2
      expected(3, :) = [8 10 12 7 8 9 10 11];
    end
  end
  for k = 3:10
    lim = [0 k + 0.5];
    set(ax, 'XLim', lim, 'YLim', lim, 'ZLim', lim);
    drawnow();
    asserts.isequal([numel(ax.XTick); numel(ax.YTick); numel(ax.ZTick)], expected(:, k - 2));
  end
  close(f);
end
