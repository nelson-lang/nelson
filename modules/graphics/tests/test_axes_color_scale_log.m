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
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f);
s = surf(ax, peaks(10));
assert_isequal(ax.ColorScale, 'linear');
%=============================================================================
% automatic CLim of a log scale: from the smallest positive value, within 4 decades
% of the largest one, or 5 with one decade added when values <= 0 are present
ax.ColorScale = 'log';
drawnow();
assert_isapprox(ax.CLim, [max(max(peaks(10))) * 1e-5, max(max(peaks(10)))], 1e-12);
cases = { ...
  [1 2; 3 100], [1 100]; ...
  [-5 2; 3 100], [0.2 100]; ...
  [0 0.5; 3 100], [0.05 100]; ...
  [1e-9 2; 3 100], [0.01 100]; ...
  [-5 1e-3; 3 100], [1e-3 100]; ...
  [-5 2; 3 1e6], [10 1e6]; ...
  [0.5 2; 3 4], [0.5 4]; ...
  [-1 -2; -3 -4], [-4 -1]};
for k = 1:size(cases, 1)
  s.ZData = cases{k, 1};
  s.CData = cases{k, 1};
  drawnow();
  assert_isapprox(ax.CLim, cases{k, 2}, 1e-10);
end
%=============================================================================
% colorbar of a log scale: one tick per decade
s.ZData = (1:10)' * (1:10);
s.CData = s.ZData;
c = colorbar(ax);
drawnow();
assert_isequal(c.Ticks, [1 10 100]);
assert_isequal(c.TickLabels, {'10^{0}'; '10^{1}'; '10^{2}'});
ax.ColorScale = 'linear';
drawnow();
assert_isequal(ax.CLim, [1 100]);
assert_isfalse(isequal(c.Ticks, [1 10 100]));
delete(c);
%=============================================================================
% colors: equal slices of [log10(low), log10(high)], values <= 0 take the first entry
ax.ColorScale = 'log';
s.ZData = zeros(4, 4);
C = [-5 0 1 0; 10 100 1000 0; 2 2 50 0; 0 0 0 0];
s.CData = C;
s.FaceColor = 'flat';
s.EdgeColor = 'none';
view(ax, 2);
ax.CLim = [1 1000];
axis(ax, 'off');
ax.Position = [0 0 1 1];
ax.XLim = [1 4];
ax.YLim = [1 4];
f.Color = 'w';
drawnow();
im = getframe(f).cdata;
[hgt, wdt, ~] = size(im);
cm = ax.Colormap;
expected = [1 1 1; 86 171 256; 26 26 145];
for i = 1:3
  for j = 1:3
    px = round((j - 0.5) / 3 * wdt);
    py = round(hgt - (i - 0.5) / 3 * hgt);
    col = double(squeeze(im(py, px, :)))' / 255;
    [~, idx] = min(sum((cm - col) .^ 2, 2));
    assert_isequal(idx, expected(i, j));
  end
end
delete(f);
%=============================================================================
% scatter markers follow the log scale
f = figure('Visible', 'off');
ax = axes(f);
sc = scatter(ax, 1:4, 1:4, 36, [1 10 100 1000], 'filled');
drawnow();
assert_isequal(ax.CLim, [1 1000]);
before = nelson.graphics.internal.webDisplayList(f);
ax.ColorScale = 'log';
assert_isfalse(isequal(before, nelson.graphics.internal.webDisplayList(f)));
delete(f);
%=============================================================================
