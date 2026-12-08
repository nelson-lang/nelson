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
% The ticks of a ruler stay 6 digit widths apart when it lies flat, and 1.8 line heights
% apart when it stands upright: the 11 ticks of [0 10] show from a length that follows the
% font of the axes.
%=============================================================================
% {font size, shortest upright ruler with 11 ticks, shortest flat ruler with 11 ticks}
cases = {8, 216, 360; 10, 270, 480; 14, 378, 660};
f = figure('Visible', 'off', 'Position', [50 50 1100 800]);
for k = 1:size(cases, 1)
  for delta = [0 -1]
    clf(f);
    ax = axes('Parent', f, 'Units', 'pixels', 'Position', [100 60 600 cases{k, 2} + delta]);
    plot(ax, [0 1], [2 3]);
    set(ax, 'FontSize', cases{k, 1}, 'YLim', [0 10]);
    drawnow();
    if delta == 0
      assert_isequal(ax.YTick, 0:10);
    else
      assert_isequal(ax.YTick, 0:2:10);
    end
    clf(f);
    ax = axes('Parent', f, 'Units', 'pixels', 'Position', [40 100 cases{k, 3} + delta 400]);
    plot(ax, [2 3], [0 1]);
    set(ax, 'FontSize', cases{k, 1}, 'XLim', [0 10]);
    drawnow();
    if delta == 0
      assert_isequal(ax.XTick, 0:10);
    else
      assert_isequal(ax.XTick, 0:2:10);
    end
  end
end
close(f);
