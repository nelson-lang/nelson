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
% A dot-set property draws the parallel coordinates chart again.
f = figure('Visible', 'off');
h = parallelplot(magic(4));
textOf = @(str) findTextByString(h, str);
h.CoordinateLabel = 'Zq';
t = textOf('Zq');
asserts.isequal(numel(t), 1);
asserts.isequal(char(t.VerticalAlignment), 'top');
h.DataLabel = 'Dq';
t = textOf('Dq');
asserts.isequal(numel(t), 1);
asserts.isequal(t.Rotation, 90);
h.Title = 'Tq';
t = textOf('Tq');
asserts.isequal(numel(t), 1);
asserts.isequal(char(t.FontWeight), 'bold');
% the rows carry the chart color, LineAlpha being its transparency
h.LineAlpha = 0.3;
rows = h.UserData.DataHandles;
asserts.isapprox(rows(1).Color(4), 0.3, 1e-12);
h.Color = [1 0 0];
rows = h.UserData.DataHandles;
asserts.isapprox(rows(1).Color, [1 0 0 0.3], 1e-12);
h.LineWidth = 3;
rows = h.UserData.DataHandles;
asserts.isequal(rows(1).LineWidth, 3);
h.FontSize = 21;
% the coordinate tick labels (axes x ruler) take the font size
asserts.isequal(hostAxes(h).FontSize, 21);
% the labels follow the font size
asserts.isapprox(textOf('Zq').FontSize, 21 * 1.1, 1e-12);
close(f);
%=============================================================================
function t = findTextByString(h, str)
  % the coordinate label and the title are those of the axes
  ax = hostAxes(h);
  t = [findobj(h.Children, 'flat', 'Type', 'text'); ax.XLabel; ax.Title];
  keep = false(size(t));
  for k = 1:numel(t)
    keep(k) = strcmp(char(t(k).String), str);
  end
  t = t(keep);
end
%=============================================================================
function ax = hostAxes(h)
  % the axes that draws the chart, kept in the chart state
  state = h.UserData;
  ax = state.Axes;
end
%=============================================================================
