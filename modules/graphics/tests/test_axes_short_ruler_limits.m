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
% A 2-D ruler too short for four ticks: two ticks at least and three places at most for
% the ticks and the ends left off them (values of the reference).
cases = [4 13 4 13; 4 9 4 10; 49 67 49 67; 0.15 1.05 0 1.05; 0.5 1.7 0.5 1.7; ...
  1.2 3.7 1.2 4; 0.5 5 0 5; 26 260 0 260; 40 130 40 130; -4.888 4.987 -5 5; ...
  -1.3 8.4 -1.3 10; 10.4 40 10.4 40; 0.51 30 0 30; 13 27.8 10 30; 0 4.3 0 5; ...
  0 7.9 0 7.9; 0 8.2 0 10; 37 79 37 79; 50 79 50 79; 50.5 79 50.5 80; ...
  5 19.3 5 19.3; 5.5 19.3 5.5 20; 2 9.3 2 10; 4.8 9.3 4.8 10; 1 32 0 32];
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
for h = [30 60]
  for k = 1:size(cases, 1)
    ax = axes(f, 'Units', 'pixels', 'Position', [60 60 300 h]);
    plot(ax, [0 1], cases(k, 1:2));
    asserts.isapprox(ax.YLim, cases(k, 3:4), 1e-12, 1e-12);
    delete(ax);
  end
end
% from four ticks on, the usual rule
ax = axes(f, 'Units', 'pixels', 'Position', [60 60 300 80]);
plot(ax, [0 1], [4 13]);
asserts.isequal(ax.YLim, [4 15]);
delete(ax);
close(f);
%=============================================================================
% A view near the top takes the same depth limits, with or without a data aspect ratio.
[X, Y] = meshgrid(1:10, 1:10);
ranges = [4 13 4 13; 0.5 5 0 5; 2.1 9.3 2.1 10; -4.888 4.987 -5 5; 49 67 49 67];
for k = 1:size(ranges, 1)
  Z = ranges(k, 1) + (ranges(k, 2) - ranges(k, 1)) * (X + Y - 2) / 18;
  for dar = [true false]
    f = figure('Visible', 'off', 'Position', [100 100 560 420]);
    surf(X, Y, Z);
    if dar
      daspect([1 1 1]);
      view(0, 90);
    else
      view(-37.5, 85);
    end
    asserts.isapprox(gca().ZLim, ranges(k, 3:4), 1e-12, 1e-12);
    close(f);
  end
end
% a lower view keeps the rule of its longer ruler
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
Z = 4 + 9 * (X + Y - 2) / 18;
surf(X, Y, Z);
view(-37.5, 60);
asserts.isequal(gca().ZLim, [4 15]);
close(f);
%=============================================================================
