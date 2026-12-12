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
% A frame describes the camera of each axes, so a reader can project it again.
f = figure('Visible', 'off');
[X, Y] = meshgrid(linspace(-3, 3, 12), linspace(-2, 2, 9));
surf(X, Y, sin(X) .* cos(Y));
xlabel('x axis');
zlabel('z axis');
view(-37.5, 30);
frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
assert_istrue(isfield(frame, 'axesCameras'));
camera = frame.axesCameras(end);
assert_istrue(camera.handle > 0);
assert_isequal(camera.view', [-37.5, 30]);
assert_isequal(numel(camera.limits), 6);
assert_isequal(numel(camera.model), 16);
assert_isequal(numel(camera.projection), 16);
assert_isequal(numel(camera.viewport), 4);
assert_istrue(camera.cameraPositionAuto);
assert_istrue(camera.cameraViewAngleAuto);
assert_istrue(camera.dataAspectRatioAuto);
assert_isfalse(camera.perspective);
assert_isequal(camera.frame', [frame.width, frame.height]);
assert_isapprox(camera.cameraPosition', get(gca, 'CameraPosition'), 1e-9);
assert_isapprox(camera.cameraViewAngle, get(gca, 'CameraViewAngle'), 1e-9);
% The surface is drawn under that camera.
assert_isequal(camera.gridMark, 0);
grid = frame.surfaceGrids(1);
assert_isequal(grid.viewport, camera.viewport);
%=============================================================================
% Its decorations come with it: ticks in axes coordinates and their labels.
decorations = camera.decorations;
assert_isequal(numel(decorations.rulers), 3);
ruler = decorations.rulers(1);
assert_isequal(ruler.ticks', get(gca, 'XTick'));
assert_isequal(ruler.labels', get(gca, 'XTickLabel')');
assert_isequal(numel(ruler.labelWidths), numel(ruler.labels));
assert_istrue(ruler.grid);
assert_istrue(ruler.hasLabel);
assert_istrue(ruler.labelPlain);
assert_istrue(ruler.labelHeight > 0);
assert_isfalse(decorations.rulers(2).hasLabel);
assert_istrue(decorations.rulers(3).hasLabel);
assert_isequal(numel(decorations.outerPosition), 4);
assert_istrue(decorations.fontSize > 0);
%=============================================================================
% Every decoration primitive names its axes and the part it belongs to.
seen = false(1, 11);
for k = 1:numel(frame.primitives)
  p = frame.primitives{k};
  if isfield(p, 'part') && p.axes == camera.handle
    seen(p.part) = true;
  end
end
% background, grid, lines, the three tick sets, the two labels and the title clip
assert_isequal(find(seen), [1 2 3 4 5 6 7 9 10]);
%=============================================================================
% A manual camera is reported as such.
set(gca, 'CameraViewAngle', 9, 'Projection', 'perspective');
frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
camera = frame.axesCameras(end);
assert_isfalse(camera.cameraViewAngleAuto);
assert_isequal(camera.cameraViewAngle, 9);
assert_istrue(camera.perspective);
close(f);
%=============================================================================
% A 2-D axes reports its camera too, seen from above.
f = figure('Visible', 'off');
plot(1:10);
frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
camera = frame.axesCameras(end);
assert_isequal(camera.view', [0, 90]);
close(f);
%=============================================================================
