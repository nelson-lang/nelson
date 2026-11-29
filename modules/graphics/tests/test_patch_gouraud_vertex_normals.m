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
% Gouraud lighting of a patch without given normals averages the normals of the
% faces around each vertex: two faces folded along a shared ridge meet without a
% step in brightness, while flat lighting shows one.
vertices = [0 0 0; 0 1 0; 0.5 0 0.3; 0.5 1 0.3; 1 0 0; 1 1 0];
faces = [1 3 4 2; 3 5 6 4];
steps = zeros(1, 2);
modes = {'flat', 'gouraud'};
for m = 1:2
  f = figure('Visible', 'off', 'Position', [100 100 300 300], 'Color', 'w');
  ax = axes(f, 'Position', [0 0 1 1]);
  patch(ax, 'Faces', faces, 'Vertices', vertices, 'FaceColor', [0.5 0.5 0.5], ...
    'EdgeColor', 'none', 'FaceLighting', modes{m});
  axis(ax, 'off');
  view(ax, 2);
  light(ax, 'Position', [-1 0 1]);
  fr = getframe(f);
  c = double(fr.cdata(:, :, 1));
  middle = round(size(c, 1) / 2);
  row = c(middle, :);
  inside = find(row < 250);
  ridge = round((inside(1) + inside(end)) / 2);
  steps(m) = abs(row(ridge - 3) - row(ridge + 3));
  close(f);
end
assert_istrue(steps(1) > 20);
assert_istrue(steps(2) < steps(1) / 3);
%=============================================================================
