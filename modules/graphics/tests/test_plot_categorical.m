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
% plot with categorical X or Y: the points sit at the codes of their categories
% on a categorical ruler, ticks on every category in category order, limits from
% the first to the last category. With hold on, new categories are appended.
% Every expected value below was measured.
%=============================================================================
f = figure('Visible', 'off');
ax = axes('Parent', f);
h = plot(ax, categorical({'b', 'a', 'c'}), [1 3 2]);
drawnow;
asserts.isequal(double(h.XData(:)'), [2 1 3]);
asserts.isequal(h.YData(:)', [1 3 2]);
asserts.istrue(iscategorical(ax.XLim));
asserts.isequal(cellstr(ax.XLim), {'a', 'c'});
asserts.isequal(cellstr(ax.XTick), {'a', 'b', 'c'});
asserts.isequal(ax.XTickLabel(:)', {'a', 'b', 'c'});
asserts.isequal(ax.YLim, [1 3]);
asserts.istrue(endsWith(class(ax.XAxis), '.CategoricalRuler'));
%=============================================================================
cla(ax);
h = plot(ax, categorical({'x'; 'y'; 'z'; 'x'}), [1 2 3 4], 'o-');
drawnow;
asserts.isequal(double(h.XData(:)'), [1 2 3 1]);
asserts.isequal(cellstr(ax.XLim), {'x', 'z'});
asserts.isequal(cellstr(ax.XTick), {'x', 'y', 'z'});
%=============================================================================
cla(ax);
h = plot(ax, [1 3 2], categorical({'b', 'a', 'c'}));
drawnow;
asserts.isequal(double(h.YData(:)'), [2 1 3]);
asserts.isequal(cellstr(ax.YLim), {'a', 'c'});
asserts.istrue(endsWith(class(ax.YAxis), '.CategoricalRuler'));
%=============================================================================
cla(ax);
plot(ax, categorical({'p', 'q', 'r'}), [1 2 3]);
hold(ax, 'on');
h2 = plot(ax, categorical({'s', 'q'}), [4 5]);
hold(ax, 'off');
drawnow;
asserts.isequal(cellstr(ax.XTick), {'p', 'q', 'r', 's'});
asserts.isequal(cellstr(ax.XLim), {'p', 's'});
close(f);
%=============================================================================
