%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% Automatic ticks of a short ruler: two ticks that are not on a limit give
% way to a finer step with at least three ticks when they cover at most half
% of the span or when they hold 0.
%=============================================================================
cases = {[1 10], [5 10]; [2 14], 2:2:14; [1 13], 2:2:12; [3 12], [5 10]; ...
  [0 6], [0 5]; [1 9], 2:2:8; [2 9], 2:2:8; [0.5 3], 1:3; [-7 7], [-5 0 5]; ...
  [11 23], 12:2:22; [6 19], 6:2:18; [1 4], 1:4; [12 38], 15:5:35; ...
  [0.1 1.3], [0.2 0.4 0.6 0.8 1 1.2]; [3 17], [5 10 15]; [2 8], 2:2:8; ...
  [1 6], [2 4 6]; [4 16], [5 10 15]; [0 10], [0 5 10]; [0 1000], [0 500 1000]};
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
for height = [30 60]
  for k = 1:size(cases, 1)
    ax = axes(f, 'Units', 'pixels', 'Position', [70 100 430 height], 'FontSize', 8);
    ax.YLim = cases{k, 1};
    drawnow();
    assert_isapprox(ax.YTick, cases{k, 2}, 1e-12);
    delete(ax);
  end
end
% taller rulers take the finer steps
ax = axes(f, 'Units', 'pixels', 'Position', [70 100 430 120], 'FontSize', 8);
ax.YLim = [4 16];
drawnow();
assert_isequal(ax.YTick, 4:2:16);
ax.YLim = [0 1000];
drawnow();
assert_isequal(ax.YTick, 0:200:1000);
delete(f);
%=============================================================================
