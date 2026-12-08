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
% A chart laid out in its outer box (piechart, donutchart, tiledlayout) keeps the
% default insets [0.13 0.11 0.095 0.075], each no larger than 133.33 pixels; the
% 'compact' padding of a tiled layout stops at 80 pixels, and 'loose' tile spacing
% at 133.33 pixels. Expected values come from the reference.
%=============================================================================
cases = {560, [0.13 0.11 0.775 0.815]; 1074, [0.1241 0.11 0.7809 0.815]; ...
  1500, [0.08889 0.11 0.8222 0.815]};
for k = 1:size(cases, 1)
  f = figure('Visible', 'off', 'Position', [0 0 cases{k, 1} 647]);
  p = piechart(f, [1 2 3]);
  drawnow();
  assert_isapprox(p.Position, cases{k, 2}, 1e-4);
  assert_isapprox(p.InnerPosition, cases{k, 2}, 1e-4);
  close(f);
  f = figure('Visible', 'off', 'Position', [0 0 cases{k, 1} 647]);
  d = donutchart(f, [1 2 3]);
  drawnow();
  assert_isapprox(d.Position, cases{k, 2}, 1e-4);
  close(f);
  f = figure('Visible', 'off', 'Position', [0 0 cases{k, 1} 647]);
  t = tiledlayout(f, 1, 1);
  a = nexttile(t);
  drawnow();
  assert_isapprox(t.Position, cases{k, 2}, 1e-4);
  assert_isapprox(a.Position, cases{k, 2}, 1e-4);
  close(f);
end
%=============================================================================
% a tall figure caps the bottom margin
f = figure('Visible', 'off', 'Position', [0 0 600 1600]);
p = piechart(f, [1 2 3]);
drawnow();
assert_isapprox(p.Position, [0.13 0.08333 0.775 0.8417], 1e-4);
close(f);
%=============================================================================
% tiles of a 2 x 2 layout: the gap between columns is capped too
expected = {560, [0.13 0.5875 0.3175 0.3375], [0.5875 0.11 0.3175 0.3375]; ...
  1074, [0.1241 0.5875 0.3284 0.3375], [0.5766 0.11 0.3284 0.3375]; ...
  1500, [0.08889 0.5875 0.3667 0.3375], [0.5444 0.11 0.3667 0.3375]};
for k = 1:size(expected, 1)
  f = figure('Visible', 'off', 'Position', [0 0 expected{k, 1} 647]);
  t = tiledlayout(f, 2, 2);
  a = nexttile(t, 1);
  b = nexttile(t, 4);
  drawnow();
  assert_isapprox(a.Position, expected{k, 2}, 1e-4);
  assert_isapprox(b.Position, expected{k, 3}, 1e-4);
  close(f);
end
%=============================================================================
% 'compact' padding: 80 pixels at most
f = figure('Visible', 'off', 'Position', [0 0 1500 647]);
t = tiledlayout(f, 1, 1, 'Padding', 'compact');
nexttile(t);
drawnow();
assert_isapprox(t.Position, [0.05333 0.0475 0.8933 0.915], 1e-4);
% the margins follow a resize of the figure; at this size the bottom band is the
% room the tick labels take plus 4 points (measured, within 1e-3: text metrics)
f.Position = [0 0 560 420];
drawnow();
assert_isapprox(t.Position, [0.065 0.061587 0.88 0.90091], 0, 1e-3);
close(f);
%=============================================================================
% the layout follows its OuterPosition
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
t = tiledlayout(f, 2, 2);
nexttile(t);
t.OuterPosition = [0 0 0.5 1];
drawnow();
assert_isapprox(t.Position, [0.065 0.11 0.3875 0.815], 1e-4);
close(f);
%=============================================================================
% a Position given by the user is kept on a resize
f = figure('Visible', 'off', 'Position', [0 0 1500 647]);
p = piechart(f, [1 2 3]);
p.Position = [0.2 0.2 0.5 0.5];
f.Position = [0 0 900 647];
drawnow();
assert_isapprox(p.Position, [0.2 0.2 0.5 0.5], 1e-12);
assert_isequal(p.PositionConstraint, 'innerposition');
close(f);
%=============================================================================
