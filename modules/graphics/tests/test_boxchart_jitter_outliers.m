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
% JitterOutliers: a 'simdTwister' stream of seed 0, restarted for each box, moves
% the k-th outlier, in the order of the data, by (u(k) - 0.5) times half the box width.
%=============================================================================
y = [1:20, 60, 63, -40];
x = outlierPositions(ones(numel(y), 1), y', {}, 'on');
assert_isapprox(x, [0.882645 0.928285 0.949751], 1e-5);
% no jitter: the outliers stand on the box
x = outlierPositions(ones(numel(y), 1), y', {}, 'off');
assert_isapprox(x, [1 1 1], 1e-6);
%=============================================================================
y1 = [1:20, 60, 61, 62, -40];
y2 = [1:20, 70, 71, -50];
g = [ones(1, numel(y1)), 2 * ones(1, numel(y2))];
x = outlierPositions(g', [y1 y2]', {'BoxWidth', 0.8}, 'on');
assert_isapprox(x, [0.8122324107 0.885256128 0.91960101 0.9524555412 1.812232411 1.885256128 1.91960101], 1e-5);
%=============================================================================
function x = outlierPositions(groups, values, args, jitter)
  % pixels of two known x positions, then the outlier markers in data units
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  ax = axes(f);
  scatter(ax, [0.75 1.25], [0 0]);
  xlim(ax, [0.5 2.5]);
  ylim(ax, [-60 80]);
  v = markerData(f);
  unit = (v(1, 2) - v(1, 1)) / 0.5;
  origin = v(1, 1) - 0.75 * unit;
  cla(ax);
  boxchart(ax, groups, values, 'JitterOutliers', jitter, args{:});
  xlim(ax, [0.5 2.5]);
  ylim(ax, [-60 80]);
  v = markerData(f);
  x = (v(1, :) - origin) / unit;
  close(f);
end
%=============================================================================
function v = markerData(f)
  drawnow();
  d = nelson.graphics.internal.webDisplayList(f);
  tok = regexp(d, '"data":"([^"]*)","edgeWidth"', 'tokens');
  b = nelson.io.base64decode(tok{end}{1});
  v = double(reshape(typecast(uint8(b), 'single'), 5, []));
end
%=============================================================================
