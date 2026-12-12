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
% Categorical data gives a CategoricalRuler: its ticks are the categories and
% stay automatic.
%=============================================================================
f = figure('Visible', 'off');
ax = axes(f);
bar(ax, categorical({'a', 'b', 'c'}), [1 2 3]);
drawnow();
c = ax.XAxis;
assert_istrue(~isempty(strfind(class(c), 'CategoricalRuler')));
assert_isequal(c.Type, 'categoricalruler');
assert_isequal(cellstr(c.Categories(:))', {'a', 'b', 'c'});
assert_isequal(c.TickValuesMode, 'auto');
assert_isequal(c.TickLabelsMode, 'auto');
assert_isequal(ax.XTickMode, 'auto');
assert_isequal(ax.XTickLabelMode, 'auto');
assert_isequal(c.TickLabels', {'a', 'b', 'c'});
assert_isequal(class(ax.XTick), 'categorical');
% the other axis stays numeric
assert_istrue(~isempty(strfind(class(ax.YAxis), 'NumericRuler')));
%=============================================================================
% horizontal bars: the y ruler is categorical
cla(ax);
barh(ax, categorical({'x', 'y'}), [2 1]);
drawnow();
assert_istrue(~isempty(strfind(class(ax.YAxis), 'CategoricalRuler')));
assert_isequal(cellstr(ax.YAxis.Categories(:))', {'x', 'y'});
assert_isequal(ax.YTickLabel', {'x', 'y'});
%=============================================================================
% numeric data plotted again gives a numeric ruler back
cla(ax);
plot(ax, 1:10);
drawnow();
assert_istrue(~isempty(strfind(class(ax.XAxis), 'NumericRuler')));
assert_isequal(class(ax.XTick), 'double');
delete(f);
%=============================================================================
% automatic limits of a categorical ruler reach half a category past the bar
% edges: three bars 0.8 wide span 3.8 categories of the plot box (to half a pixel)
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
bar(ax, categorical({'apple', 'pear', 'plum'}), [3 5 2]);
drawnow();
box = ax.Position .* [560 420 560 420];
r = barRects(f);
assert_isequal(size(r, 1), 3);
assert_isapprox(r(:, 3), repmat(box(3) * 0.8 / 3.8, 3, 1), 1e-3);
assert_istrue(abs(r(1, 1) - box(1) - box(3) * 0.5 / 3.8) < 0.5);
% grouped bars: the outer edges of the groups set the extent
cla(ax);
bar(ax, categorical({'apple', 'pear', 'plum'}), [1 2 3; 2 3 4]');
drawnow();
r = barRects(f);
edge = min(r(:, 1));
assert_istrue(abs(edge - box(1) - box(3) * 0.5 / (3.757142857 - 0.242857143)) < 0.5);
delete(f);
%=============================================================================
function r = barRects(f)
  % x, y, width and height in pixels of the bars of a figure
  r = zeros(0, 4);
  dl = jsondecode(nelson.graphics.internal.webDisplayList(f));
  prims = dl.primitives;
  for k = 1:numel(prims)
    if iscell(prims), p = prims{k}; else, p = prims(k); end
    if strcmp(p.kind, 'rects')
      v = double(typecast(uint8(nelson.text.internal.base64Decode(p.data)), 'single'));
      r = [r; reshape(v, 4, [])'];
    end
  end
end
%=============================================================================
