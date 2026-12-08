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
% violinplot of a vector or of a matrix draws one violin per column at the
% categories '1', '2', ... of a categorical ruler, each violin in the ColorOrder
% color of its SeriesIndex; text or categorical groups are the categories of the
% ruler, a held categorical axes keeps its categories. Numeric groups keep a
% numeric ruler.
%=============================================================================
rng(0);
Y = randn(100, 3);
f = figure('Visible', 'off');
v = violinplot(Y);
ax = gca;
drawnow();
asserts.istrue(endsWith(class(ax.XAxis), '.CategoricalRuler'));
asserts.isequal(ax.XAxis.Categories, {'1'; '2'; '3'});
asserts.isequal(ax.XTickLabel, {'1'; '2'; '3'});
colors = ax.ColorOrder;
for k = 1:3
  asserts.isequal(v(k).SeriesIndex, k);
  asserts.isequal(v(k).FaceColor, colors(k, :));
  asserts.isequal(v(k).EdgeColor, colors(k, :));
  asserts.isequal(unique(double(v(k).XData)), k);
end
hold on
v2 = violinplot(randn(50, 2));
asserts.isequal(ax.XAxis.Categories, {'1'; '2'; '3'});
asserts.isequal(unique(double(v2(2).XData)), 2);
close(f);
%=============================================================================
f = figure('Visible', 'off');
v = violinplot(randn(100, 1), 'FaceColor', [1 0 0]);
ax = gca;
asserts.istrue(endsWith(class(ax.XAxis), '.CategoricalRuler'));
asserts.isequal(ax.XAxis.Categories, {'1'});
asserts.isequal(v.FaceColor, [1 0 0]);
asserts.isequal(v.FaceColorMode, 'manual');
close(f);
%=============================================================================
f = figure('Visible', 'off');
violinplot(randn(30, 4), 'Orientation', 'horizontal');
ax = gca;
asserts.istrue(endsWith(class(ax.YAxis), '.CategoricalRuler'));
asserts.istrue(endsWith(class(ax.XAxis), '.NumericRuler'));
close(f);
%=============================================================================
f = figure('Visible', 'off');
v = violinplot(categorical({'b'; 'a'; 'b'; 'a'; 'b'; 'a'}), (1:6)');
ax = gca;
asserts.isequal(numel(v), 1);
asserts.isequal(ax.XAxis.Categories, {'a'; 'b'});
asserts.isequal(ax.XTickLabel, {'a'; 'b'});
close(f);
%=============================================================================
f = figure('Visible', 'off');
violinplot([1 1 2 2 2 3]', randn(6, 1));
ax = gca;
asserts.istrue(endsWith(class(ax.XAxis), '.NumericRuler'));
asserts.isequal(ax.XLim, [0.5 3.5]);
close(f);
%=============================================================================
