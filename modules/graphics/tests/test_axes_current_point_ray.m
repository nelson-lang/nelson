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
% Axes CurrentPoint: the line of sight through the center of the pointer pixel, cut by
% the axes box (the back point first in perspective); off the box, its points on the
% camera plane (the camera itself in perspective) and on the target plane.
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f, 'Units', 'pixels', 'Position', [61 51 300 220]);
plot(ax, 1:10);
drawnow();
assert_isapprox(current_point(f, ax, [200 150]), [4.65 4.522727273 1; 4.65 4.522727273 -1], 1e-8);
expected = [0.01666666667 0.02272727273 1; 0.01666666667 0.02272727273 -1];
assert_isapprox(current_point(f, ax, [61 51]), expected, 1e-8);
expected = [-1.35 -1.386363636 17.32050808; -1.35 -1.386363636 0];
assert_isapprox(current_point(f, ax, [20 20]), expected, 1e-8);
expected = [10.01666667 10.02272727 17.32050808; 10.01666667 10.02272727 0];
assert_isapprox(current_point(f, ax, [361 271]), expected, 1e-8);
ax.Projection = 'perspective';
drawnow();
expected = [4.607109178 4.464239789 -1; 4.65 4.522727273 1];
assert_isapprox(current_point(f, ax, [200 150]), expected, 1e-7);
expected = [5 5 17.32050808; -1.739081024 -1.777672755 0];
assert_isapprox(current_point(f, ax, [20 20]), expected, 1e-7);
%=============================================================================
cla(ax);
ax.Projection = 'orthographic';
[X, Y, Z] = peaks(20);
surf(ax, X, Y, Z);
drawnow();
expected = [-2.673119631 -3 6.715540784; 1.930842296 3 -5.190554487];
assert_isapprox(current_point(f, ax, [200 150]), expected, 1e-6);
expected = [-3 0.2591618063 -5.115736102; -2.518661961 0.8864537521 -6.36050238];
assert_isapprox(current_point(f, ax, [120 90]), expected, 1e-6);
expected = [2.444379263 -0.9371963405 10; 3 -0.2130972989 8.563134637];
assert_isapprox(current_point(f, ax, [300 230]), expected, 1e-6);
expected = [-36.84153446 -39.23753382 67.22737845; -9.447270157 -3.536633502 -3.615674951];
assert_isapprox(current_point(f, ax, [20 20]), expected, 1e-5);
% Perspective: the line of sight goes through the camera; the back point comes first. The
% reference reads it with a field of view slightly narrower than the one it draws (about
% 1 pixel at 200 150): the points here follow the drawing.
ax.Projection = 'perspective';
drawnow();
for pixel = [200 150; 120 90; 300 230]'
  p = current_point(f, ax, pixel');
  camera = ax.CameraPosition;
  assert_istrue(norm(cross(p(1, :) - camera, p(2, :) - camera)) < 1e-6 * norm(camera)^2);
  assert_istrue(norm(p(1, :) - camera) > norm(p(2, :) - camera));
  assert_istrue(on_box_face(ax, p(1, :)) && on_box_face(ax, p(2, :)));
end
expected = [-27.39426431 -35.70090031 72.66280221; -8.528069514 -3.071457407 -3.025807226];
p = current_point(f, ax, [20 20]);
assert_isapprox(p(1, :), expected(1, :), 1e-8);
camera = ax.CameraPosition;
assert_istrue(norm(cross(p(2, :) - camera, expected(2, :) - camera)) / norm(expected(2, :) - camera)^2 < 2e-2);
%=============================================================================
% logarithmic x and reversed y
ax.Projection = 'orthographic';
ax.XScale = 'log';
ax.XLim = [0.1 10];
ax.YDir = 'reverse';
drawnow();
expected = [0.128516865 3 6.715540784; 4.401635734 -3 -5.190554487];
assert_isapprox(current_point(f, ax, [200 150]), expected, 1e-6);
ax.Projection = 'perspective';
drawnow();
p = current_point(f, ax, [200 150]);
assert_isapprox(p(:, 2), [-3; 3], 1e-12);
close(f);
%=============================================================================
function tf = on_box_face(ax, point)
  limits = [ax.XLim; ax.YLim; ax.ZLim];
  inside = all(point(:) >= limits(:, 1) - 1e-9 & point(:) <= limits(:, 2) + 1e-9);
  tf = inside && any(abs(point(:) - limits(:, 1)) < 1e-9 | abs(point(:) - limits(:, 2)) < 1e-9);
end
%=============================================================================
function p = current_point(f, ax, pixel)
  nelson.graphics.internal.figureMouseEvent(f, 'press', pixel, 'web');
  nelson.graphics.internal.figureMouseEvent(f, 'release', pixel, 'web');
  p = ax.CurrentPoint;
end
%=============================================================================
