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
% The functions the engine calls to draw a chart again after a set, and to sample
% a function line, are private: they are not on the path, but the engine still
% finds them.
%=============================================================================
names = {'areaRefresh', 'bubblecloudRefresh', 'heatmapRefresh', 'parallelplotRefresh', ...
  'polarGridRefresh', 'polarhistogramRefresh', 'polarscatterRefresh', ...
  'scatterhistogramRefresh', 'stackedplotRefresh', 'stemRefresh', 'wordcloudRefresh', ...
  'fplotSample', '__heatmap_refresh__', '__polar_refresh__', '__fplot_sample__'};
for k = 1:numel(names)
  assert_isequal(exist(names{k}), 0);
end
%=============================================================================
% heatmap: a new scaling gives new automatic color limits
f = figure('Visible', 'off');
h = heatmap(f, [1 2; 3 4]);
assert_isequal(h.ColorLimits, [1 4]);
h.ColorScaling = 'scaledcolumns';
drawnow();
assert_isequal(h.ColorLimits, [0 1]);
delete(f);
%=============================================================================
% stem: a set of BaseValue moves the foot of the stems
f = figure('Visible', 'off');
h = stem(axes(f), 1:3, [2 3 4]);
h.BaseValue = 1;
drawnow();
lines = findall(h.Parent, 'Type', 'line');
yData = get(lines, 'YData');
assert_istrue(any(cellfun(@(y) isequaln(y, [1 2 NaN 1 3 NaN 1 4 NaN]), yData)));
delete(f);
%=============================================================================
% polar axes: new limits draw the grid again
f = figure('Visible', 'off');
p = polarplot(linspace(0, 2 * pi, 10), 1:10);
ax = ancestor(p, 'polaraxes');
ax.RLim = [0 20];
drawnow();
assert_isequal(ax.RLim, [0 20]);
assert_isequal(ax.RTick(end), 20);
delete(f);
%=============================================================================
% fplot: a new XRange samples the function again
f = figure('Visible', 'off');
h = fplot(@sin, [0 1]);
h.XRange = [0 2];
drawnow();
assert_isapprox(max(h.XData), 2, 1e-12);
assert_isapprox(h.YData(end), sin(2), 1e-12);
delete(f);
%=============================================================================
