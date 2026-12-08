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
% Padding and TileSpacing bands follow the decorations (TightInset) of the tiles.
W = 560; H = 420; S = [W H W H];
%=============================================================================
% 'tight': the bands are the decorations, an axes OuterPosition is its plot box
% plus its decorations
f = figure('Visible', 'off', 'Position', [100 100 W H]);
t = tiledlayout(f, 2, 2, 'TileSpacing', 'tight', 'Padding', 'tight');
for k = 1:4, ax(k) = nexttile(t); plot(ax(k), 1:10); end
drawnow();
ti = ax(1).TightInset .* S;
tin = t.InnerPosition .* S;
assert_isapprox(tin(1), ti(1), 1e-6);
assert_isapprox(tin(2), ti(2), 1e-6);
assert_isapprox(W - tin(1) - tin(3), ti(3), 1e-6);
p1 = ax(1).Position .* S; p2 = ax(2).Position .* S; p3 = ax(3).Position .* S;
assert_isapprox(p2(1) - p1(1) - p1(3), ti(3) + ti(1), 1e-6);
assert_isapprox(p1(2) - p3(2) - p3(4), ti(4) + ti(2), 1e-6);
o1 = ax(1).OuterPosition .* S;
assert_isapprox(o1, [p1(1) - ti(1), p1(2) - ti(2), p1(3) + ti(1) + ti(3), p1(4) + ti(2) + ti(4)], 1e-6);
assert_isapprox(ax(1).OuterPosition, [0 0.5 0.5 0.5], 0, 1e-6);
%=============================================================================
% 'none': the plot boxes touch
t.TileSpacing = 'none';
drawnow();
p1 = ax(1).Position .* S; p2 = ax(2).Position .* S;
assert_isapprox(p2(1) - p1(1) - p1(3), 0, 0, 1e-9);
close(f);
%=============================================================================
% 'compact' and 'loose': the larger of a share of the layout and the decorations plus
% 4 or 8 points
modes = {'compact', 'compact', [36.4 22.67 30.8 15.75], [39.2 29.47]; ...
    'loose', 'loose', [72.8 46.2 53.2 31.5], [78.4 58.8]; ...
    'compact', 'loose', [72.8 46.2 53.2 31.5], [39.2 29.47]};
for m = 1:size(modes, 1)
  f = figure('Visible', 'off', 'Position', [100 100 W H]);
  t = tiledlayout(f, 2, 2, 'TileSpacing', modes{m, 1}, 'Padding', modes{m, 2});
  for k = 1:4, ax(k) = nexttile(t); plot(ax(k), 1:10); end
  drawnow();
  tin = t.InnerPosition .* S;
  pad = [tin(1), tin(2), W - tin(1) - tin(3), H - tin(2) - tin(4)];
  p1 = ax(1).Position .* S; p4 = ax(4).Position .* S;
  gap = [p4(1) - p1(1) - p1(3), p1(2) - p4(2) - p4(4)];
  assert_isapprox(pad, modes{m, 3}, 0, 1);
  assert_isapprox(gap, modes{m, 4}, 0, 1);
  close(f);
end
%=============================================================================
% large tick labels widen the compact bands
f = figure('Visible', 'off', 'Position', [100 100 W H]);
t = tiledlayout(f, 2, 2, 'TileSpacing', 'compact', 'Padding', 'compact');
for k = 1:4, ax(k) = nexttile(t); plot(ax(k), 1:10); ax(k).FontSize = 24; end
drawnow();
ti = ax(1).TightInset .* S;
tin = t.InnerPosition .* S;
assert_isapprox(tin(1), ti(1) + 16 / 3, 1e-6);
p1 = ax(1).Position .* S; p2 = ax(2).Position .* S;
assert_isapprox(p2(1) - p1(1) - p1(3), ti(3) + ti(1) + 16 / 3, 1e-6);
close(f);
%=============================================================================
% the last tile plotted after its creation moves the bands
f = figure('Visible', 'off', 'Position', [100 100 W H]);
t = tiledlayout(f, 2, 2, 'TileSpacing', 'tight', 'Padding', 'tight');
for k = 1:4, ax(k) = nexttile(t); end
for k = 1:4, plot(ax(k), 1:1000); end
drawnow();
ti = ax(4).TightInset .* S;
tin = t.InnerPosition .* S;
assert_isapprox(tin(1), ti(1), 1e-6);
assert_isapprox(tin(1), 30.93, 0, 1);
close(f);
%=============================================================================
% a tile in pixels gets its boxes in pixels
f = figure('Visible', 'off', 'Position', [100 100 W H]);
t = tiledlayout(f, 2, 2, 'TileSpacing', 'tight', 'Padding', 'tight');
for k = 1:4, ax(k) = nexttile(t); plot(ax(k), 1:10); end
drawnow();
ax(1).Units = 'pixels';
drawnow();
assert_isapprox(ax(1).Position, [18.33 228.3 255.9 185.9], 0, 1.5);
close(f);
%=============================================================================
