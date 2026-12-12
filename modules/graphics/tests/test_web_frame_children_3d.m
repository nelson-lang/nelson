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
% A solid curve of a 3-D axes goes to the GPU as a line mesh, in axes coordinates.
f = figure('Visible', 'off');
t = linspace(0, 4 * pi, 50);
plot3(cos(t), sin(t), t, 'LineWidth', 2);
frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
assert_isequal(numel(frame.webglMeshes), 1);
mesh = frame.webglMeshes(1);
assert_isfalse(mesh.drawFaces);
assert_isequal(mesh.positionsLength, 3 * numel(t));
assert_isequal(mesh.lineIndicesLength, 2 * (numel(t) - 1));
assert_isequal(mesh.triangleIndicesLength, 0);
assert_isapprox(mesh.lineWidth, 2 * 96 / 72, 1e-9);
camera = frame.axesCameras(end);
assert_isequal(mesh.viewport, camera.viewport);
% Its flat copy stays out of the frame.
for k = 1:numel(frame.primitives)
  p = frame.primitives{k};
  assert_isfalse(strcmp(p.kind, 'polyline') && isfield(p, 'part') && p.part == 11);
end
close(f);
%=============================================================================
% A dashed curve goes to the GPU too, with its dash pattern in pixels.
f = figure('Visible', 'off');
plot3(cos(t), sin(t), t, '--');
frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
mesh = frame.webglMeshes(1);
assert_isequal(numel(mesh.lineDash), 2);
assert_istrue(all(mesh.lineDash > 0));
close(f);
%=============================================================================
% Markers of a 3-D axes carry their depth, a text the point it is attached to.
f = figure('Visible', 'off');
scatter3([1 2 3], [1 2 3], [1 2 3]);
text(2, 2, 2, 'here');
frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
markers = 0;
anchored = 0;
for k = 1:numel(frame.primitives)
  p = frame.primitives{k};
  if ~isfield(p, 'part') || p.part ~= 11
    continue;
  end
  if strcmp(p.kind, 'points')
    markers = markers + 1;
    depths = typecast(uint8(nelson.io.base64decode(p.depthsB64)), 'single');
    assert_isequal(numel(depths), p.count);
  elseif strcmp(p.kind, 'text') && strcmp(p.text, 'here')
    anchored = anchored + 1;
    assert_isequal(numel(p.anchor), 3);
  end
end
assert_isequal(markers, 1);
assert_isequal(anchored, 1);
close(f);
%=============================================================================
% A 2-D axes keeps its plain primitives.
f = figure('Visible', 'off');
plot(1:10, 'o-');
frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
assert_isfalse(isfield(frame, 'webglMeshes'));
for k = 1:numel(frame.primitives)
  assert_isfalse(isfield(frame.primitives{k}, 'depthsB64'));
end
close(f);
%=============================================================================
