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
% Upright tick labels stack 1.8 line heights apart, the ascent and the descent of
% the font each rounded to whole device pixels: on a screen scaled to 125 % a
% 8.5 pt font takes 16 device pixels (12.8 px), a 9 pt font 17 (13.6 px), a 10 pt
% font 19 (15.2 px), and the ruler offers half a pixel less than its length.
% Every expected value below was measured, for the scale of the figure.
%=============================================================================
% font size, figure height, ticks at 100 %, ticks at 125 %
cases = [8.5 126 3 3; 8.5 142 6 3; 8.5 144 6 6; 8.5 282 11 6; 8.5 284 11 11; ...
  9 152 3 6; 9 300 6 6; 9 302 6 11; 10 170 6 3; 10 336 11 6; 10 338 11 11];
f = figure('Visible', 'off', 'Position', [100 100 560 300]);
ratio = f.DevicePixelRatio;
close(f);
if abs(ratio - 1) < 1e-9
  column = 3;
elseif abs(ratio - 1.25) < 1e-9
  column = 4;
else
  column = 0;
end
for k = 1:size(cases, 1)
  f = figure('Visible', 'off', 'Position', [100 100 560 cases(k, 2)]);
  ax = axes(f);
  plot(ax, 0:10, 0:10);
  ax.FontSize = cases(k, 1);
  drawnow;
  n = numel(ax.YTick);
  if column > 0
    asserts.isequal(n, cases(k, column));
  else
    asserts.istrue(any(n == [3 6 11]));
  end
  close(f);
end
%=============================================================================
