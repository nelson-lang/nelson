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
% With TickLabelInterpreter 'latex', a tick label is set as math in its serif
% font: the axes keeps the room of its whole block, a fraction under the x
% ruler deepening the inset, and moves its plot box up when laid out from its
% OuterPosition. The values are those of the reference.
%=============================================================================
cases = {{'$\alpha$', '$x^2$', '$\frac{1}{2}$', 'abc'}, {'1', '2', '3', '4'}, ...
         {'$\sqrt{2}$', '$\pi$', '$2\pi$', '$e$'}};
tightBottom = [0.1204, 0.0671, 0.0804];
positionBottom = [0.1231, 0.1100, 0.1100];
for k = 1:numel(cases)
  f = figure('Visible', 'off', 'Position', [100 100 560 300], 'Color', 'w');
  a = axes(f, 'Position', [0.1 0.25 0.85 0.65], 'FontSize', 14);
  plot(a, 1:4, [1 3 2 4]);
  a.TickLabelInterpreter = 'latex';
  a.XTick = 1:4;
  a.XTickLabel = cases{k};
  drawnow;
  ti = a.TightInset;
  closeEnough = abs(ti(2) - tightBottom(k)) < 1e-2;
  asserts.istrue(closeEnough, sprintf('case %d: TightInset(2) %g', k, ti(2)));
  a.PositionConstraint = 'outerposition';
  a.OuterPosition = [0 0 1 1];
  drawnow;
  p = a.Position;
  asserts.isapprox(p(2), positionBottom(k), 6e-3);
  close(f);
end
%=============================================================================
% the fraction stands higher than a plain label: its picture has dark pixels
% further under the ruler
f = figure('Visible', 'off', 'Position', [100 100 560 300], 'Color', 'w');
a = axes(f, 'Position', [0.1 0.3 0.85 0.6], 'FontSize', 14);
plot(a, 1:4, [1 3 2 4]);
a.TickLabelInterpreter = 'latex';
a.XTick = 1:4;
a.XTickLabel = {'1', '2', '$\frac{1}{2}$', '4'};
fr = getframe(f);
dark = all(fr.cdata < 128, 3);
% the picture is larger than the figure on a scaled screen
scale = size(fr.cdata, 1) / 300;
rulerRow = round(300 * scale * (1 - 0.3));
below = dark(rulerRow + round(3 * scale):end, :);
columnsFrac = round(560 * scale * (0.1 + 0.85 * 2 / 3)) + round((-12:12) * scale);
columnsTwo = round(560 * scale * (0.1 + 0.85 / 3)) + round((-12:12) * scale);
depthFrac = find(any(below(:, columnsFrac), 2), 1, 'last');
depthTwo = find(any(below(:, columnsTwo), 2), 1, 'last');
asserts.istrue(depthFrac > depthTwo + 8 * scale);
close(f);
%=============================================================================
