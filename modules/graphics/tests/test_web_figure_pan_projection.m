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
% The curve of a 3-D axes travels as a line mesh: its pixels come from the mesh matrices.
function points = coloredPoints(f, color)
  bytes = nelson.graphics.internal.webFigureFrame(f);
  headerLength = double(typecast(bytes(5:8), 'uint32'));
  frame = jsondecode(char(bytes(9:8 + headerLength)));
  points = [];
  for k = 1:numel(frame.webglMeshes)
    mesh = frame.webglMeshes(k);
    if iscell(mesh), mesh = mesh{1}; end
    if mesh.drawFaces || max(abs(mesh.lineColor(:)' - [color 1])) > 1e-6
      continue;
    end
    first = 8 + headerLength + mesh.positionsBin(1) + 1;
    xyz = reshape(double(typecast(bytes(first:first + mesh.positionsBin(2) - 1), 'single')), 3, []);
    clip = reshape(mesh.projection, 4, 4) * reshape(mesh.model, 4, 4) * [xyz; ones(1, size(xyz, 2))];
    viewport = mesh.viewport(:)';
    points = [points, viewport(1:2)' + (clip(1:2, :) ./ clip(4, :) + 1) / 2 .* viewport(3:4)'];
  end
  asserts.istrue(~isempty(points));
end
f = figure('Visible', 'off');
a1 = subplot(2, 2, 1); plot(1:5, 'Color', [1 0 1]);
a2 = subplot(2, 2, 2); plot3([0 1 2], [0 1 0], [0 1 2], 'Color', [0 1 1]);
a3 = subplot(2, 2, 3); surf(peaks(5));
a4 = subplot(2, 2, 4); plot(5:-1:1);
% A small rotation switches an originally 2D curve to camera-based panning.
view(a1, 3.5, 87);
drawnow();
fh = nelson.graphics.internal.webGraphicsHandle(f, 'number');
ah = nelson.graphics.internal.webGraphicsHandle(a1, 'number');
for angleMode = {'auto', 'manual'}
  set(a1, 'CameraViewAngleMode', angleMode{1});
  drawnow();
  before = coloredPoints(f, [1 0 1]);
  other = coloredPoints(f, [0 1 1]);
  position = a1.CameraPosition; target = a1.CameraTarget;
  nelson.graphics.internal.webFigureAction(fh, jsonencode(struct('action', 'pan', ...
    'axesHandle', ah, 'dxFrac', 0.1, 'dyFrac', 0.04)));
  asserts.istrue(~isequal(coloredPoints(f, [1 0 1]), before));
  asserts.isequal(coloredPoints(f, [0 1 1]), other);
  asserts.isapprox(a1.CameraPosition - position, a1.CameraTarget - target, 1e-8);
  asserts.isequal(a1.CameraViewAngleMode, angleMode{1});
end
close(f);
