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
% Automatic tick labels write four decimals at least, one more than the span of
% the ticks needs, and fifteen significant digits at most. A value those decimals
% write exactly loses its trailing zeros; any other keeps them all. Values from
% the reference, in a 560 x 420 figure.
manualTicks = {[pi 2*pi 3*pi], [1/3 2/3 1], [0 1/7 2/7 3/7], [1 1+1e-6 1+2e-6], ...
  [0.123456789 0.5], [1 1.00001], [2.5 2.50000001], [0 sqrt(2) 3], ...
  [-1/3 0 1/3], [10/3 20/3 10], [0.1 0.2 0.3000001], [1e5/3 2e5/3], ...
  [0 1 1+1e-12], [5 5+eps(5) 5+2*eps(5)]};
manualLabels = {{'3.1416', '6.2832', '9.4248'}, {'0.3333', '0.6667', '1'}, ...
  {'0', '0.1429', '0.2857', '0.4286'}, {'1', '1.000001', '1.000002'}, ...
  {'0.1235', '0.5'}, {'1', '1.00001'}, {'2.5', '2.50000001'}, {'0', '1.4142', '3'}, ...
  {'-0.3333', '0', '0.3333'}, {'3.3333', '6.6667', '10'}, {'0.1', '0.2', '0.3000'}, ...
  {'3.3333', '6.6667'}, {'0', '1', '1'}, {'5', '5', '5'}};
for k = 1:numel(manualTicks)
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  ax = axes(f);
  plot(ax, 0:10, 0:10);
  t = manualTicks{k};
  span = t(end) - t(1);
  ax.XLim = [t(1) - span * 0.1, t(end) + span * 0.1];
  ax.XTick = t;
  drawnow();
  assert_isequal(cellstr(ax.XTickLabel)', manualLabels{k});
  close(f);
end
%=============================================================================
% Automatic ticks of narrow manual limits: the labels tell the ticks apart.
limitsCases = {[1 1+1e-6], [1 1+5e-6], [3.14159 3.14160], [100 100.00001], ...
  [0.5 0.5+3e-7], [-2 -2+2e-6], [1234.5 1234.5001], [0.1 0.7]};
limitsLabels = {{'1', '1.0000002', '1.0000004', '1.0000006', '1.0000008', '1.000001'}, ...
  {'1', '1.000001', '1.000002', '1.000003', '1.000004', '1.000005'}, ...
  {'3.14159', '3.141592', '3.141594', '3.141596', '3.141598', '3.1416'}, ...
  {'100', '100.000002', '100.000004', '100.000006', '100.000008', '100.00001'}, ...
  {'0.5', '0.50000005', '0.5000001', '0.50000015', '0.5000002', '0.50000025', '0.5000003'}, ...
  {'-2', '-1.9999995', '-1.999999', '-1.9999985', '-1.999998'}, ...
  {'1234.5', '1234.50002', '1234.50004', '1234.50006', '1234.50008', '1234.5001'}, ...
  {'0.1', '0.2', '0.3', '0.4', '0.5', '0.6', '0.7'}};
for k = 1:numel(limitsCases)
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  ax = axes(f);
  plot(ax, 1:10);
  ax.XLim = limitsCases{k};
  drawnow();
  assert_isequal(cellstr(ax.XTickLabel)', limitsLabels{k});
  close(f);
end
%=============================================================================
% Labels wider than the room between their ticks: the ticks keep their count and
% the first label stays, then one every two ticks.
crowdedCases = {[1 1+1e-9], [7 7+1e-11]};
crowdedLabels = {{'1', '', '1.0000000004', '', '1.0000000008', ''}, ...
  {'7', '', '7.000000000004', '', '7.000000000008', ''}};
for k = 1:numel(crowdedCases)
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  ax = axes(f);
  plot(ax, 1:10);
  ax.XLim = crowdedCases{k};
  drawnow();
  assert_isequal(numel(ax.XTick), 6);
  assert_isequal(cellstr(ax.XTickLabel)', crowdedLabels{k});
  close(f);
end
%=============================================================================
% A wider figure gives more ticks, each with less room: three steps for the widest label.
f = figure('Visible', 'off', 'Position', [100 100 660 420]);
ax = axes(f);
plot(ax, 1:10);
ax.XLim = [7 7+1e-11];
drawnow();
labels = cellstr(ax.XTickLabel)';
assert_isequal(numel(ax.XTick), 11);
assert_isequal(labels, {'7', '', '', '7.000000000003', '', '', '7.000000000006', '', '', ...
  '7.000000000009', ''});
close(f);
%=============================================================================
% Labels given by the user are left whole.
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
plot(ax, 1:10);
ax.XLim = [1 1+1e-9];
ax.XTickLabel = {'a', 'b', 'c', 'd', 'e', 'f'};
drawnow();
assert_isequal(cellstr(ax.XTickLabel)', {'a', 'b', 'c', 'd', 'e', 'f'});
close(f);
%=============================================================================
