%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 4-->
% <--ADV-CLI MODE-->
%=============================================================================
% getframe captures a figure that shows a chart at the resolution of the screen
% (Position x DevicePixelRatio), as it does a figure that shows axes.
%=============================================================================
makers = {@() stackedplot(magic(4)), @() piechart([1 2 3]), @() donutchart([1 2 3]), ...
  @() scatterhistogram(rand(20, 1), rand(20, 1)), @() bubblecloud([3 2 1]), ...
  @() parallelplot(magic(4)), @() heatmap(magic(4)), @() plot(1:3)};
for k = 1:numel(makers)
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  makers{k}();
  drawnow();
  frame = getframe(f).cdata;
  asserts.isequal(size(frame, 2), round(560 * f.DevicePixelRatio));
  asserts.isequal(size(frame, 1), round(420 * f.DevicePixelRatio));
  close(f);
end
%=============================================================================
