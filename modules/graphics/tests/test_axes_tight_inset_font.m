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
% Room the tick labels take around the plot box, by font size: the label is as wide as its
% advance rounded up and as high as the rounded ascent and descent of the font; its gap to
% the ruler is a fifth of the font size, plus up to two points from 8 to 10 points.
%=============================================================================
% {font size, [left bottom right top]}
cases = { ...
  8, [17.13 14.13 3 6]; ...
  10, [24.33 20.33 4 7.5]; ...
  12, [28.87 22.87 4.5 8.5]; ...
  16, [36.93 30.93 6 12]; ...
  20, [46 38 7.5 15]};
f = figure('Visible', 'off', 'Position', [50 50 1100 800]);
for k = 1:size(cases, 1)
  clf(f);
  ax = axes('Parent', f, 'Units', 'pixels', 'Position', [100 100 600 500]);
  plot(ax, [0 1], [0 1]);
  set(ax, 'FontSize', cases{k, 1});
  drawnow();
  assert_istrue(all(abs(ax.TightInset - cases{k, 2}) < 0.02));
end
close(f);
