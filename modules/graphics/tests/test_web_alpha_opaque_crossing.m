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
% web figure: an opaque plane crosses two translucent spheres that intersect.
% Seen from the front, the halves of the spheres behind the plane are hidden and
% the halves in front blend over it; beside the plane all four layers blend over
% the white axes. A square in front of the spheres hides them.
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
[A, B, C] = sphere(30);
surf(A, B, C, 'FaceAlpha', 0.4, 'EdgeColor', 'none', 'FaceColor', [0 0.4 0.8]);
hold('on');
surf(A * 0.5 + 0.6, B * 0.5, C * 0.5, 'FaceAlpha', 0.6, 'EdgeColor', 'none', 'FaceColor', [0.9 0.2 0.1]);
[X, Z] = meshgrid(linspace(-1.5, 0.4, 5), linspace(-1.5, 1.5, 5));
surf(X, 0 * X, Z, 'FaceColor', [0.2 0.8 0.2], 'EdgeColor', 'none');
[X, Z] = meshgrid(linspace(0.6, 1.3, 2), linspace(-1.3, -0.5, 2));
surf(X, 0 * X - 1.5, Z, 'FaceColor', [1 0.85 0], 'EdgeColor', 'none');
hold('off');
axis('equal');
view(0, 0);
frame = getframe(f);
close(f);
img = double(frame.cdata);
total = size(img, 1) * size(img, 2);
blue = [0 0.4 0.8];
red = [0.9 0.2 0.1];
green = [0.2 0.8 0.2];
yellow = [1 0.85 0];
over = @(color, alpha, below) alpha * color + (1 - alpha) * below;
near = @(color) max(abs(img - reshape(255 * color, 1, 1, 3)), [], 3) < 10;
% In front of the plane: the near side of the big sphere, and of both spheres.
bigOverPlane = near(over(blue, 0.4, green));
bothOverPlane = near(over(blue, 0.4, over(red, 0.6, green)));
% Beside the plane, both spheres from back to front: blue, red, red, blue.
inside = near(over(blue, 0.4, over(red, 0.6, over(red, 0.6, over(blue, 0.4, [1 1 1])))));
assert_istrue(sum(bigOverPlane(:)) > 0.05 * total);
assert_istrue(sum(bothOverPlane(:)) > 0.004 * total);
assert_istrue(sum(inside(:)) > 0.01 * total);
% The far side of the big sphere, behind the plane, never adds its blue.
leak = near(over(blue, 0.4, over(blue, 0.4, green)));
assert_istrue(sum(leak(:)) < 0.001 * total);
% The plane is on the left of the picture, the blend of four layers on the right.
[~, planeColumns] = find(bigOverPlane);
[~, insideColumns] = find(inside);
assert_istrue(median(planeColumns) < median(insideColumns));
% The square in front hides the spheres: it keeps its colour, never tinted blue.
square = near(yellow);
tinted = near(over(blue, 0.4, yellow));
assert_istrue(sum(square(:)) > 0.003 * total);
assert_istrue(sum(tinted(:)) < 0.0005 * total);
%=============================================================================
