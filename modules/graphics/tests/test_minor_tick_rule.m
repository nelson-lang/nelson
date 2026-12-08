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
% Automatic minor ticks cut each major interval: in steps of half a unit when
% its leading digits form a whole number from 2 to 4, in steps of a unit from
% 5 to 9, and in five parts otherwise. Expected steps come from the reference.
%=============================================================================
f = figure('Visible', 'off');
ax = axes(f);
plot(ax, [0 400], [0 1]);
ax.XMinorTick = 'on';
steps = [1 1.2 1.5 2 2.5 3 4 4.5 6 7 7.2 8 9 12 15 30 45 90];
minor = [0.2 0.24 0.3 0.5 0.5 0.5 0.5 0.9 1 1 1.44 1 1 2.4 3 5 9 10];
for k = 1:numel(steps)
  d = steps(k);
  ax.XLim = [0 4 * d];
  ax.XTick = 0:d:4 * d;
  drawnow();
  m = ax.XAxis.MinorTickValues;
  assert_isapprox(m(2) - m(1), minor(k), 1e-9);
end
delete(f);
%=============================================================================
% polar rulers follow the same rule
f = figure('Visible', 'off');
pax = polaraxes(f);
polarplot(pax, 1:3, 1:3);
drawnow();
assert_isapprox(pax.ThetaAxis.MinorTickValues(1:6), [5 10 15 20 25 35], 1e-9);
pax.ThetaTick = 0:45:315;
drawnow();
assert_isapprox(pax.ThetaAxis.MinorTickValues(1:5), [9 18 27 36 54], 1e-9);
assert_isequal(pax.ThetaAxis.MinorTickValuesMode, 'auto');
delete(f);
%=============================================================================
