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
% Jitter of a parallelplot: row r moves by Jitter * (u(r) - 0.5) times the extent
% of a coordinate shared between its m distinct values, the same draw u(r) on
% every coordinate. The draws come from a dsfmt19937 stream seeded with 0: the
% chart is the same each time and the random state is left alone. A constant
% coordinate stands half way up, its rows centred around it.
%=============================================================================
f = figure('Visible', 'off');
data = [repmat([1 2 3], 5, 1); 3 1 2];
u = rand(RandStream('dsfmt19937', 'Seed', 0), 6, 1) - 0.5;
h = parallelplot(data, 'Jitter', 1);
N = h.UserData.NormalizedData;
% two distinct values on each coordinate: half of the extent
expected = [zeros(5, 1), ones(5, 2); 1 0 0] + repmat(u / 2, 1, 3);
assert_isapprox(N, expected, 1e-12);
assert_istrue(all(abs(N(1, :) - [-0.2347 0.7653 0.7653]) < 1e-4));
% the axes show the moved rows with a twentieth of their extent around them
ax = hostAxes(h);
extent = max(N(:)) - min(N(:));
assert_isapprox(ax.YLim, [min(N(:)) - 0.05 * extent, max(N(:)) + 0.05 * extent], 1e-12);
%---------------------------------------------------------------------------
% the default is 0.1; 0 leaves the rows on their values
h = parallelplot(data);
assert_isequal(h.Jitter, 0.1);
assert_isapprox(h.UserData.NormalizedData, [zeros(5, 1), ones(5, 2); 1 0 0] + repmat(0.1 * u / 2, 1, 3), 1e-12);
h.Jitter = 0;
assert_isequal(h.UserData.NormalizedData, [zeros(5, 1), ones(5, 2); 1 0 0]);
h.Jitter = 0.5;
assert_isapprox(h.UserData.NormalizedData(:, 1), 0.5 * u / 2 + [zeros(5, 1); 1], 1e-12);
%---------------------------------------------------------------------------
% a change of the jitter or of the line style updates the drawn rows in place
rows = h.UserData.DataHandles;
h.Jitter = 1;
assert_istrue(all(h.UserData.DataHandles == rows));
assert_isapprox(rows(1).YData, [0 1 1] + u(1) / 2, 1e-12);
extent = 1 + (max(u) - min(u)) / 2;
assert_isapprox(ax.YLim, [min(u) / 2 - 0.05 * extent, 1 + max(u) / 2 + 0.05 * extent], 1e-12);
h.LineWidth = 3;
h.LineAlpha = 0.4;
assert_istrue(all(h.UserData.DataHandles == rows));
assert_isequal(rows(2).LineWidth, 3);
assert_isapprox(rows(2).Color(4), 0.4, 1e-12);
% new data draws the rows again
h.Data = data(1:3, :);
assert_isequal(numel(h.UserData.DataHandles), 3);
assert_isfalse(any(isgraphics(rows)));
%---------------------------------------------------------------------------
% the gap depends on the distinct values of each coordinate
h = parallelplot([1 1; 1 2; 1 3; 1 4; 1 5; 2 6], 'Jitter', 1);
offsets = h.UserData.NormalizedData - [0 0; 0 0.2; 0 0.4; 0 0.6; 0 0.8; 1 1];
assert_isapprox(offsets, [u / 2, u / 6], 1e-12);
%---------------------------------------------------------------------------
% without normalization, in data units
values = [1 10; 2 20; 3 30; 4 40];
h = parallelplot(values, 'Jitter', 1, 'DataNormalization', 'none');
assert_isapprox(h.UserData.NormalizedData - values, [u(1:4) * 0.75, u(1:4) * 7.5], 1e-12);
%---------------------------------------------------------------------------
% a constant coordinate stands half way up
h = parallelplot([1 5; 2 5; 3 5; 4 5], 'Jitter', 0);
assert_isequal(h.UserData.NormalizedData(:, 2), 0.5 * ones(4, 1));
h.Jitter = 1;
assert_isapprox(h.UserData.NormalizedData(:, 2), 0.5 + u(1:4) - mean(u(1:4)), 1e-12);
assert_istrue(all(abs(h.UserData.NormalizedData(1, :) - [-0.1174 0.2996]) < 1e-4));
%---------------------------------------------------------------------------
% the missing values keep their row draws
h = parallelplot([1 1; NaN 2; 3 3; 4 NaN; 1 1], 'Jitter', 1);
N = h.UserData.NormalizedData;
assert_istrue(isnan(N(2, 1)) && isnan(N(4, 2)));
assert_isapprox(N(5, :), [0 0] + u(5) / 3, 1e-12);
%---------------------------------------------------------------------------
% the random state is left alone
rng(4);
first = rand(1, 3);
rng(4);
h = parallelplot(data, 'Jitter', 1);
assert_isequal(rand(1, 3), first);
%---------------------------------------------------------------------------
% Jitter is a scalar from 0 to 1
rejected = false;
try
  parallelplot(data, 'Jitter', 2);
catch e
  rejected = contains(e.message, 'Jitter');
end
assert_istrue(rejected);
h = parallelplot(data);
assert_checkerror('h.Jitter = -0.1;', _('Value must be in the range [0 1].'));
close(f);
%=============================================================================
function ax = hostAxes(h)
  % the axes that draws the chart, kept in the chart state
  state = h.UserData;
  ax = state.Axes;
end
%=============================================================================
