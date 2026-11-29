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
% While a 3D box stretches to fill its axes, PlotBoxAspectRatio reports the unit cube scaled
% by the plot box width along the screen, its height upward and the smaller of the two in
% depth: each data axis takes the length its unit edge then has, the largest set to 1. A wide
% box reads the same at every elevation, a tall one does not. Measured values.
%=============================================================================
% {figure size, view, PlotBoxAspectRatio}
cases = { ...
  [560 420], [-37.5 30], [1 0.941882 0.851789]; ...
  [560 420], [15 60], [1 0.816405 0.800451]; ...
  [800 400], [45 10], [1 1 0.658166]; ...
  [800 400], [60 80], [0.747228 1 0.580969]; ...
  [400 600], [0 10], [0.639742 0.653939 1]; ...
  [400 600], [0 60], [0.687421 1 0.805214]; ...
  [600 600], [45 30], [0.968863 0.968863 1]};
for k = 1:size(cases, 1)
  f = figure('Visible', 'off', 'Position', [50 50 cases{k, 1}]);
  ax = axes('Parent', f);
  plot3(ax, [0 1], [0 1], [0 1]);
  view(ax, cases{k, 2});
  drawnow();
  asserts.isapprox(ax.PlotBoxAspectRatio, cases{k, 3}, 0, 1e-5);
  asserts.isequal(ax.PlotBoxAspectRatioMode, 'auto');
  close(f);
end
