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
% A scatter histogram follows the size of its figure: its font as the font of an
% axes, its axes laid out again for the new size.
%=============================================================================
x = [1 2 3 4 5 6 7 8 2 3]';
y = [2 4 1 5 3 6 2 7 4 3]';
f = figure('Visible', 'off', 'Position', [100 100 300 500]);
s = scatterhistogram(f, x, y);
drawnow();
assert_isequal(s.FontSize, 9.5);
fresh = s.Position;
close(f);
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
s = scatterhistogram(f, x, y);
drawnow();
assert_isequal(s.FontSize, 10);
f.Position = [100 100 300 500];
drawnow();
pause(0.5);
drawnow();
assert_isequal(s.FontSize, 9.5);
% within 3 pixels of a chart drawn at that size
assert_istrue(all(abs(s.Position - fresh) .* [300 500 300 500] < 3));
% a FontSize given to the chart holds
s.FontSize = 12;
f.Position = [100 100 560 420];
drawnow();
pause(0.5);
drawnow();
assert_isequal(s.FontSize, 12);
close(f);
%=============================================================================
% the smooth style draws a normal kernel density: bandwidth from the median
% absolute deviation, 1201 points over the data range widened by a tenth
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
s = scatterhistogram(f, x, y, 'HistogramDisplayStyle', 'smooth');
drawnow();
if isprop(s, 'UserData')
  % the distribution objects of this implementation
  state = s.UserData;
  L = state.XHistogram(1);
  assert_isequal(numel(L.XData), 1201);
  assert_isapprox([min(L.XData), max(L.XData)], [0.3 8.7], 1e-12);
  assert_isapprox(L.YData(1:3), [0.063652562 0.063961872 0.064271657], 1e-8);
  % the count axes take the automatic limits of the part within the data limits
  assert_isapprox(state.XHistogramAxes.YLim, [0.05 0.15], 1e-12);
  assert_isapprox(state.YHistogramAxes.XLim, [0.0677321474 0.1658353512], 1e-9);
  % a style that goes from a density to a histogram draws the distributions again
  s.HistogramDisplayStyle = 'bar';
  drawnow();
  state = s.UserData;
  assert_isequal(state.XHistogram(1).Type, 'histogram');
  assert_isequal(char(state.XHistogram(1).DisplayStyle), 'bar');
  s.HistogramDisplayStyle = 'stairs';
  drawnow();
  state = s.UserData;
  assert_isequal(char(state.XHistogram(1).DisplayStyle), 'stairs');
  s.HistogramDisplayStyle = 'smooth';
  drawnow();
  state = s.UserData;
  assert_isequal(state.XHistogram(1).Type, 'line');
  assert_isequal(numel(state.YHistogram(1).YData), 1201);
end
assert_isequal(char(s.HistogramDisplayStyle), 'smooth');
close(f);
%=============================================================================
% groups: each group has its own density over the range of all the data
f = figure('Visible', 'off');
s = scatterhistogram(f, (1:6)', (1:6)', 'GroupData', [1 1 1 2 2 2]', ...
  'HistogramDisplayStyle', 'smooth');
drawnow();
if isprop(s, 'UserData')
  state = s.UserData;
  assert_isequal(numel(state.XHistogram), 2);
  for k = 1:2
    assert_isapprox([min(state.XHistogram(k).XData), max(state.XHistogram(k).XData)], [0.5 6.5], 1e-12);
  end
end
close(f);
%=============================================================================
