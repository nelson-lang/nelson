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
% A heatmap with log color scaling gives its colorbar minor ticks at 2 to 9 times each power of
% ten, placed at their natural logarithm.
f = figure('Visible', 'off');
h = heatmap(f, magic(5) .^ 2, 'ColorScaling', 'log');
% the parts of the chart are hidden, reachable through its UserData
cb = h.UserData.Colorbar;
assert_istrue(isgraphics(cb, 'colorbar'));
limits = cb.Limits;
values = cb.MinorTickValues_Hidden;
expected = log((2:9)' * 10 .^ (0:3));
expected = sort(expected(expected >= limits(1) & expected <= limits(2)))';
assert_isapprox(values, expected, 1e-12);
assert_istrue(~any(strcmp(properties(cb), 'MinorTickValues_Hidden')));
close(f);
%=============================================================================
% A colorbar of a log color scale draws minor ticks, a linear one none (reference).
f = figure('Visible', 'off', 'Position', [100 100 560 420], 'Color', 'w');
ax = axes(f);
imagesc(ax, logspace(0, 3, 50)' * ones(1, 10));
ax.ColorScale = 'log';
colorbar(ax);
logTicks = edgeTickCount(getframe(f).cdata);
ax.ColorScale = 'linear';
linearTicks = edgeTickCount(getframe(f).cdata);
close(f);
% 4 major and 24 minor ticks between 1 and 1000, 10 major ticks on the linear bar
assert_istrue(logTicks >= 26);
assert_istrue(linearTicks <= 12);
%=============================================================================
function count = edgeTickCount(frame)
  % ticks drawn inward from the right edge of the colorbar: rows whose pixels just inside the
  % edge darken toward the tick color, against the color of the bar further in
  img = double(frame);
  [h, w, ~] = size(img);
  gray = abs(img(:, :, 1) - img(:, :, 3)) < 25 & mean(img, 3) < 120;
  edge = 0;
  for x = w:-1:round(w / 2)
    if sum(gray(:, x)) > 0.4 * h
      edge = x;
      break
    end
  end
  assert_istrue(edge > 0);
  tick = [38 38 38];
  marked = false(h, 1);
  for y = 1:h
    bar = reshape(img(y, edge - 14, :), 1, 3);
    span = dot(bar - tick, bar - tick);
    if span < 2000
      continue
    end
    coverage = 0;
    for L = 1:10
      p = reshape(img(y, edge - L, :), 1, 3);
      coverage = coverage + min(max(dot(bar - p, bar - tick) / span, 0), 1);
    end
    marked(y) = coverage > 0.6;
  end
  count = sum(diff([0; marked]) == 1);
end
%=============================================================================
