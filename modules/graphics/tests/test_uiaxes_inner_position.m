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
% The InnerPosition of a uiaxes is its plot box: its outer box (Position) less, on each
% side, the room its tick labels, labels and title take, and at least 5 pixels.
%=============================================================================
outerBox = [41 31 400 300];
f = uifigure('Visible', 'off', 'Position', [100 100 560 420], 'Color', [1 1 1]);
ax = uiaxes(f, 'Position', outerBox);
assert_isequal(ax.PositionConstraint, 'outerposition');
assert_isequal(ax.Position, outerBox);
assert_isequal(ax.OuterPosition, outerBox);
% without decoration: 5 pixels on each side
set(ax, 'XTick', [], 'YTick', []);
assert_isapprox(insets(ax), [5 5 5 5], 1e-9);
% the tick labels take room on the left and at the bottom
set(ax, 'XTickMode', 'auto', 'YTickMode', 'auto');
withTicks = insets(ax);
assert_isapprox(withTicks, max(ax.TightInset, 5), 1e-9);
assert_istrue(withTicks(1) > 15 && withTicks(1) < 26);
assert_istrue(withTicks(2) > 13 && withTicks(2) < 22);
assert_isapprox(withTicks(3), 5, 1e-9);
% a title, then the labels, each on its own side and at once
title(ax, 'T');
withTitle = insets(ax);
assert_istrue(withTitle(4) > withTicks(4) + 8);
assert_isapprox(withTitle(1:3), withTicks(1:3), 1e-9);
xlabel(ax, 'x');
withXLabel = insets(ax);
assert_istrue(withXLabel(2) > withTitle(2) + 10);
ylabel(ax, 'y');
withYLabel = insets(ax);
assert_istrue(withYLabel(1) > withXLabel(1) + 10);
assert_isapprox(withYLabel, max(ax.TightInset, 5), 1e-9);
% a larger font
ax.FontSize = 20;
assert_istrue(all(insets(ax) >= withYLabel - 1e-9));
assert_istrue(insets(ax)(1) > withYLabel(1) + 5);
close(f);
%=============================================================================
% the plot box is drawn where InnerPosition says, for a shown and for a hidden figure
visible = {'on', 'off'};
for k = 1:2
  f = uifigure('Visible', visible{k}, 'Position', [100 100 560 420], 'Color', [1 1 1]);
  ax = uiaxes(f, 'Position', outerBox);
  set(ax, 'Color', [1 0 0]);
  title(ax, 'T');
  xlabel(ax, 'x');
  ylabel(ax, 'y');
  drawnow();
  frame = getframe(f);
  cdata = frame.cdata;
  scale = size(cdata, 2) / 560;
  % a red pixel blended with an antialiased axis line (about [200 8 8]) still belongs
  % to the plot box
  plotBox = cdata(:, :, 1) > 150 & cdata(:, :, 2) < 60 & cdata(:, :, 3) < 60;
  [rows, cols] = find(plotBox);
  drawn = [(min(cols) - 1) / scale + 1, (size(cdata, 1) - max(rows)) / scale + 1, ...
    (max(cols) - min(cols) + 1) / scale, (max(rows) - min(rows) + 1) / scale];
  assert_istrue(all(abs(drawn - ax.InnerPosition) <= 2.5));
  % the frame of the uiaxes is that plot box
  axesFrame = getframe(ax);
  frameSize = [size(axesFrame.cdata, 2), size(axesFrame.cdata, 1)];
  assert_istrue(all(abs(frameSize - ax.InnerPosition(3:4) * scale) <= 1.5));
  inFrame = axesFrame.cdata(:, :, 1) > 150 & axesFrame.cdata(:, :, 2) < 60 & axesFrame.cdata(:, :, 3) < 60;
  assert_istrue(sum(inFrame(:)) > 0.95 * numel(inFrame));
  close(f);
end
%=============================================================================
% an InnerPosition set by the user drives the outer box
f = uifigure('Visible', 'off', 'Position', [100 100 560 420]);
ax = uiaxes(f, 'Position', outerBox);
ax.InnerPosition = [90 80 340 240];
assert_isequal(ax.PositionConstraint, 'innerposition');
assert_isapprox(ax.InnerPosition, [90 80 340 240], 1e-9);
assert_isapprox(ax.Position, ax.OuterPosition, 1e-9);
outer = ax.OuterPosition;
assert_istrue(outer(1) < 90 && outer(2) < 80);
assert_istrue(outer(1) + outer(3) >= 90 + 340 + 5 - 1e-9);
close(f);
%=============================================================================
% margins [left bottom right top] between the outer box and the plot box
% an automatic plot box aspect ratio reads the shape of the plot box, texts included
f = uifigure('Visible', 'off', 'Position', [100 100 640 480]);
ax = uiaxes(f, 'Position', [10 10 400 300]);
drawnow();
inner = ax.InnerPosition;
asserts.isapprox(ax.PlotBoxAspectRatio, [1, inner(4) / inner(3), inner(4) / inner(3)], 1e-10);
plot(ax, 1:10);
title(ax, 'T');
xlabel(ax, 'x');
ylabel(ax, 'y');
drawnow();
inner = ax.InnerPosition;
asserts.isapprox(ax.PlotBoxAspectRatio(2), inner(4) / inner(3), 1e-10);
asserts.istrue(ax.PlotBoxAspectRatio(2) < 0.7);
ax.Position = [10 10 200 300];
drawnow();
inner = ax.InnerPosition;
asserts.isapprox(ax.PlotBoxAspectRatio, [inner(3) / inner(4), 1, inner(3) / inner(4)], 1e-10);
delete(f);
%=============================================================================
function margins = insets(ax)
  outer = ax.OuterPosition;
  inner = ax.InnerPosition;
  margins = [inner(1:2) - outer(1:2), outer(1:2) + outer(3:4) - inner(1:2) - inner(3:4)];
end
%=============================================================================
