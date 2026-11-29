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
% web figure: three translucent planes that cross blend in depth order in each
% quadrant, not one whole plane over the others. Behind the nearest plane the
% green one shows through, so where red is in front of blue a pixel reads
% green, blue, red from back to front, and the other way round elsewhere.
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
[P, Q] = meshgrid(linspace(-1, 1, 5));
surf(P, Q, 0 * P, 'FaceAlpha', 0.5, 'FaceColor', [1 0 0], 'EdgeColor', 'none');
hold('on');
surf(P, 0 * P, Q, 'FaceAlpha', 0.5, 'FaceColor', [0 0.6 0], 'EdgeColor', 'none');
surf(0 * P, P, Q, 'FaceAlpha', 0.5, 'FaceColor', [0 0 1], 'EdgeColor', 'none');
hold('off');
axis('equal');
frame = getframe(f);
close(f);
img = double(frame.cdata);
pixels = reshape(img, [], 3);
% Each layer covers half of what lies behind it, over the white axes.
behind = 0.5 * [0 0.6 0] + 0.5 * [1 1 1];
redOverBlue = 255 * (0.5 * [1 0 0] + 0.5 * (0.5 * [0 0 1] + 0.5 * behind));
blueOverRed = 255 * (0.5 * [0 0 1] + 0.5 * (0.5 * [1 0 0] + 0.5 * behind));
nearRedOverBlue = all(abs(pixels - redOverBlue) < 12, 2);
nearBlueOverRed = all(abs(pixels - blueOverRed) < 12, 2);
% A quadrant of the planes spans hundreds of pixels.
minimum = 0.002 * size(pixels, 1);
assert_istrue(sum(nearRedOverBlue) > minimum);
assert_istrue(sum(nearBlueOverRed) > minimum);
%=============================================================================
