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
% tight limits of a function plot: an end within 1 % of the extent aligned on the power
% of ten below it moves to the aligned value
f = figure('Visible', 'off');
ax = axes(f);
cases = {@(x) 0.98 * x, [-5 5]; @(x) 0.97 * x, [-4.85 4.85]; @(x) 0.98 * x + 20, [15 24.9]; ...
  @(x) 0.99 * x + 20, [15 25]; @(x) 10 * 0.98 * x, [-49 49]; @(x) 10 * 0.99 * x, [-50 50]; ...
  @(x) 1.96 * x / 5, [-2 2]; @(x) 2.46 * x / 5, [-2.46 2.46]};
for k = 1:size(cases, 1)
  h = fplot(ax, cases{k, 1}, [-5 5]);
  drawnow();
  asserts.isapprox(ax.YLim, cases{k, 2}, 1e-12);
  delete(h);
end
h = fplot(ax, @(x) sin(2 * x));
drawnow();
asserts.isequal(ax.YLim, [-1 1]);
asserts.isequal(ax.XLim, [-5 5]);
close(f);
%=============================================================================
f = figure('Visible', 'off');
ax = axes(f);
h = fsurf(ax, @(u, v) u .* cos(v), @(u, v) u .* sin(v), @(u, v) v, [0 5 -5 5]);
drawnow();
asserts.isequal(ax.XLim, [-5 5]);
asserts.isequal(ax.YLim, [-5 5]);
asserts.isequal(ax.XTick, [-5 0 5]);
delete(h);
h = fsurf(ax, @(x, y) x + 0 * y, [-4.9 4.9]);
drawnow();
asserts.isequal(ax.XLim, [-5 5]);
delete(h);
h = fsurf(ax, @(x, y) x + 0 * y, [-4.85 4.85]);
drawnow();
asserts.isapprox(ax.XLim, [-4.85 4.85], 1e-6);
close(f);
%=============================================================================
% other plots keep their tight limits on the data
f = figure('Visible', 'off');
ax = axes(f);
plot(ax, [-5 5], [-4.9 4.9]);
ax.YLimitMethod = 'tight';
drawnow();
asserts.isapprox(ax.YLim, [-4.9 4.9], 1e-12);
close(f);
%=============================================================================
