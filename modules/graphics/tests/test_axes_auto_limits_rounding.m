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
% Automatic limits follow the data to its last bit: an end one rounding error past a tick
% goes to the next tick, an end one rounding error short of a tick is on it.
%=============================================================================
f = figure('Visible', 'off', 'Position', [50 50 560 420]);
% {data, lower limit, upper limit, number of ticks}
cases = { ...
  [0 0.1 * 3], 0, 0.35, 8; ...
  [0 0.7 + 0.1], 0, 0.7 + 0.1, 9; ...
  [-0.26 -0.12], -0.26, -0.12, 8; ...
  [-(0.1 * 3) 0], -(0.1 * 3), 0.05, 8; ...
  [1e-17 9], 0, 9, 10; ...
  [0 9 * (1 - 1e-12)], 0, 9, 10; ...
  [-6 8], -6, 8, 8; ...
  [-6 8 + eps(8)], -6, 10, 9};
for k = 1:size(cases, 1)
  clf(f);
  ax = axes('Parent', f);
  plot(ax, [0 1], cases{k, 1});
  drawnow();
  assert_isapprox(ax.YLim, [cases{k, 2}, cases{k, 3}], 1e-12);
  assert_isequal(numel(ax.YTick), cases{k, 4});
end
close(f);
%=============================================================================
% data on a tick is kept as it is, not replaced by the tick
f = figure('Visible', 'off', 'Position', [50 50 560 420]);
ax = axes('Parent', f);
plot(ax, [0 1], [0 0.7 + 0.1]);
drawnow();
assert_isequal(ax.YLim(2), 0.7 + 0.1);
close(f);
%=============================================================================
% One end only goes to a tick when both ends would give too many ticks; when the limit
% summed from the lower tick misses its last tick, the limits stay on the data.
f = figure('Visible', 'off', 'Position', [50 50 420 300]);
ax = axes('Parent', f);
plot(ax, [1.8 7.2], [1.8 7.2]);
drawnow();
assert_isapprox(ax.XLim, [1.8 8], 1e-12);
assert_isapprox(ax.XTick, 2:8, 1e-12);
assert_isapprox(ax.YLim, [1 8], 1e-12);
clf(f);
ax = axes('Parent', f);
v = ([1.8 7.2] - 6) * 0.1;
plot(ax, v, v);
drawnow();
assert_isequal(ax.XLim, v);
assert_isapprox(ax.XTick, -0.4:0.1:0.1, 1e-9);
assert_isapprox(ax.YLim, [-0.5 0.2], 1e-12);
close(f);
