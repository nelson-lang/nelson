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
% A text changing its Units converts its Position through the limits the axes shows, even
% when nothing read them back since a plot set them, and the limits span the plot box.
%=============================================================================
f = figure('Visible', 'off', 'Position', [50 50 560 420]);
ax = axes('Parent', f);
plot(ax, 1:10);
drawnow();
points = [1 1; 10 10; 5.5 5.5; 1 10];
expected = [0 0; 1 1; 0.5 0.5; 0 1];
for k = 1:size(points, 1)
  t = text(ax, points(k, 1), points(k, 2), 'a');
  set(t, 'Units', 'normalized');
  asserts.isapprox(t.Position(1:2), expected(k, :), 0, 1e-4);
  set(t, 'Units', 'data');
  asserts.isapprox(t.Position(1:2), points(k, :), 0, 1e-9);
end
% the middle of the box in pixels, from the lower left corner of the axes
t = text(ax, 5.5, 5.5, 'b');
set(t, 'Units', 'pixels');
asserts.isapprox(t.Position(1), 218, 0, 0.5);
% a second axes whose limits nobody read
ax2 = axes('Parent', f, 'Position', [0.6 0.6 0.3 0.3]);
plot(ax2, 1:10);
drawnow();
t2 = text(ax2, 5.5, 5.5, 'c');
set(t2, 'Units', 'normalized');
% the limits of a small axes go to its ticks, here [0 10]
limits = [ax2.XLim; ax2.YLim];
asserts.isapprox(t2.Position(1:2), ((5.5 - limits(:, 1)) ./ diff(limits, 1, 2)).', 0, 1e-4);
close(f);
