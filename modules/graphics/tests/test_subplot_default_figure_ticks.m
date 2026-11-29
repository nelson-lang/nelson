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
[previousFigurePosition, previousFigureVisible] = graphics_test_reference_figure_position();
referenceFigureCleanup = onCleanup(@() set(groot(), 'DefaultFigurePosition', previousFigurePosition, ...
  'DefaultFigureVisible', previousFigureVisible)); %#ok<NLS0004>
f = figure('Visible', 'off');
X = linspace(-pi, pi) * 2;
Y1 = cos(X) .* exp(-2 * X);
Y2 = cos(X * 2) .* exp(-2 * X);
Y3 = cos(X * 3) .* exp(-2 * X);
Y4 = cos(X * 4) .* exp(-2 * X);
ax1 = subplot(4, 1, 1);
plot(X, Y1, 'b');
ax2 = subplot(4, 1, 2);
plot(X, Y2, 'r');
ax3 = subplot(4, 1, 3);
plot(X, Y3, 'g');
ax4 = subplot(4, 1, 4);
plot(X, Y4, 'k');
drawnow();
% The common exponent over each y ruler takes more than the top margin of a row of four:
% every plot box gives up the same height, and keeps its bottom.
bottoms = [0.767258064516129 0.548172043010753 0.329086021505376 0.11];
axs = [ax1 ax2 ax3 ax4];
for k = 1:4
  ax = axs(k);
  asserts.isequal(ax.FontSize, 8.5);
  asserts.isapprox(ax.Position(2), bottoms(k), 1e-9);
  asserts.isapprox(ax.Position(4), 0.1502743287, 2e-4);
  asserts.isequal(ax.YTick, [0 100000 200000]);
  asserts.isequal(ax.YTickLabel, {'0'; '1'; '2'});
  asserts.isequal(ax.XTick, -8:2:8);
end
close(f);
%=============================================================================
