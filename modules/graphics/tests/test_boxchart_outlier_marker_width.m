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
% The outlier markers of a boxchart keep their thin outline: LineWidth widens the
% box, the median and the whiskers only.
%=============================================================================
thin = outlierInk(0.5);
thick = outlierInk(3);
asserts.istrue(thin > 0);
asserts.isequal(thick, thin);
%=============================================================================
function ink = outlierInk(lineWidth)
  f = figure('Visible', 'off', 'Position', [100 100 400 400]);
  ax = axes(f, 'Units', 'pixels', 'Position', [50 50 300 300]);
  boxchart(ax, [1 2 3 4 5 6 7 30]', 'LineWidth', lineWidth);
  ylim(ax, [0 32]);
  drawnow();
  frame = double(getframe(f).cdata);
  scale = size(frame, 2) / 400;
  height = size(frame, 1);
  % the outlier at y = 30, in the middle of the axes
  row = height - round((50 + 30 / 32 * 300) * scale);
  col = round(200 * scale);
  half = round(12 * scale);
  window = frame(row - half:row + half, col - half:col + half, :);
  ink = sum(sum(window(:, :, 3) - window(:, :, 1) > 60));
  close(f);
end
%=============================================================================
