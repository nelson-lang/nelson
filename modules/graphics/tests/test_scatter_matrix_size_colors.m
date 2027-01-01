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
close all
%=============================================================================
m = [1 2; 3 4; 5 6];
sizes = {20, m * 10, []};
for k = 1:numel(sizes)
  f = figure;
  s = scatter(m, m, sizes{k});
  co = f.CurrentAxes.ColorOrder;
  asserts.isequal(s(1).CData, co(1, :));
  asserts.isequal(s(2).CData, co(2, :));
  asserts.isequal(s(1).CDataMode, 'auto');
  asserts.isequal(s(2).CDataMode, 'auto');
  f = figure;
  s = scatter3(m, m, m, sizes{k});
  co = f.CurrentAxes.ColorOrder;
  asserts.isequal(s(1).CData, co(1, :));
  asserts.isequal(s(2).CData, co(2, :));
  asserts.isequal(s(1).CDataMode, 'auto');
  asserts.isequal(s(2).CDataMode, 'auto');
  close all
end
%=============================================================================
f = figure;
s = scatter(m, m, 20, 'filled');
co = f.CurrentAxes.ColorOrder;
asserts.isequal(s(1).CData, co(1, :));
asserts.isequal(s(2).CData, co(2, :));
asserts.isequal(s(2).MarkerFaceColor, 'flat');
asserts.isequal(s(2).MarkerEdgeColor, 'none');
f = figure;
s = scatter3(m, m, m, 'filled');
co = f.CurrentAxes.ColorOrder;
asserts.isequal(s(1).CData, co(1, :));
asserts.isequal(s(2).CData, co(2, :));
%=============================================================================
f = figure;
s = scatter(m, m, 'LineWidth', 2);
co = f.CurrentAxes.ColorOrder;
asserts.isequal(s(1).CData, co(1, :));
asserts.isequal(s(2).CData, co(2, :));
%=============================================================================
figure;
s = scatter(m, m, 20, 'r');
asserts.isequal(s(1).CData, [1 0 0]);
asserts.isequal(s(2).CData, [1 0 0]);
figure;
s = scatter3(m, m, m, 20, [0 1 0]);
asserts.isequal(s(1).CData, [0 1 0]);
asserts.isequal(s(2).CData, [0 1 0]);
%=============================================================================
% A later call on a held axes continues the color order
f = figure;
scatter(m, m, 20);
hold on
s = scatter([1 2], [3 4], 20);
co = f.CurrentAxes.ColorOrder;
asserts.isequal(s.CData, co(3, :));
%=============================================================================
close all
%=============================================================================
