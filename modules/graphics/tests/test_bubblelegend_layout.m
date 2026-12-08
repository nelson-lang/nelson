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
% The box of a bubble legend fits its bubbles, bracket, labels and title.
S = [560 420 560 420];
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
bubblechart(ax, 1:3, 1:3, [1 5 10]);
bl = bubblelegend(ax);
drawnow();
assert_isapprox(bl.Position .* S, [374.9 212.2 121.6 165.9], 0, 1);
assert_isequal(bl.LimitLabels, {'1'; '10'});
assert_isequal(bl.NumBubbles, 3);
% two bubbles: one bubble and one gap less
bl.NumBubbles = 2;
drawnow();
assert_isapprox(bl.Position .* S, [374.9 270.1 121.6 108], 0, 1);
refused = false;
try
  bl.NumBubbles = 4;
catch err
  refused = contains(err.message, 'must be 2 or 3');
end
assert_istrue(refused);
bl.NumBubbles = 3;
% a title adds a band of 1.5 times the font size in points
bl.Title.String = 'Size';
drawnow();
assert_isapprox(bl.Position .* S, [374.9 198.6 121.6 179.5], 0, 1);
bl.Title.String = '';
close(f);
% wider labels widen the box
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
bubblechart(ax, 1:3, 1:3, [1 100 1000]);
bl = bubblelegend(ax);
drawnow();
assert_isequal(bl.LimitLabels, {'1'; '1000'});
assert_isapprox(bl.Position .* S, [361.3 212.2 135.2 165.9], 0, 1.5);
close(f);
%=============================================================================
% horizontal and telescopic styles
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
bubblechart(ax, 1:3, 1:3, [1 5 10]);
bl = bubblelegend(ax, 'Style', 'horizontal');
drawnow();
assert_isapprox(bl.Position .* S, [290.6 284.8 205.9 93.33], 0, 1);
bl.Style = 'telescopic';
drawnow();
assert_isapprox(bl.Position .* S, [384.3 284.8 112.3 93.33], 0, 1);
close(f);
%=============================================================================
% the size range of the bubbles sizes the legend
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
bubblechart(ax, 1:3, 1:3, [1 5 10]);
bl = bubblelegend(ax);
bubblesize(ax, [10 40]);
drawnow();
assert_isapprox(bl.Position .* S, [388.3 224.6 108.2 153.6], 0, 1);
close(f);
%=============================================================================
% automatic limits: the largest bubble radius around the data, following bubblesize
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
bubblechart(ax, 1:3, 1:3, [1 5 10]);
drawnow();
assert_isapprox(ax.XLim, [0.816564 3.18344], 0, 1e-3);
assert_isapprox(ax.YLim, [0.755211 3.24479], 0, 1e-3);
bubblesize(ax, [10 40]);
drawnow();
assert_isapprox(ax.XLim, [0.858044 3.14196], 0, 1e-3);
close(f);
%=============================================================================
