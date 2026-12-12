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
% A concave or self-intersecting patch face is filled inside its outline only,
% with the even-odd rule, and a translucent face is blended once everywhere.
%=============================================================================
% Pixel at data point (x, y) of an axes that fills the whole frame.
pixelAt = @(F, lim, x, y) double(squeeze(F.cdata(...
  min(size(F.cdata, 1), max(1, round((lim(4) - y) / (lim(4) - lim(3)) * size(F.cdata, 1) + 0.5))), ...
  min(size(F.cdata, 2), max(1, round((x - lim(1)) / (lim(2) - lim(1)) * size(F.cdata, 2) + 0.5))), :)))';
isWhite = @(rgb) all(rgb > 245);
newFrame = @() figure('Visible', 'off', 'Color', [1 1 1], 'Position', [100 100 400 300]);
%=============================================================================
% Area under a curve that dips below its baseline.
lim = [0 10 -1 19];
x = linspace(0, 10, 400);
y = sin(3 * x) .* exp(-x / 8) * 10 + 8;
[xq, yq] = meshgrid(linspace(0.1, 9.9, 60), linspace(-0.9, 18.9, 60));
fq = sin(3 * xq) .* exp(-xq / 8) * 10 + 8;
slope = exp(-xq / 8) * 10 .* (3 * cos(3 * xq) - sin(3 * xq) / 8);
expected = yq > min(0, fq) & yq < max(0, fq);
% Skip samples within about two pixels of the outline.
nearBoundary = abs(yq - fq) < 0.5 + 0.06 * abs(slope) | abs(yq) < 0.5;
for faceAlpha = [1, 0.15]
  f = newFrame();
  ax = axes('Parent', f, 'Position', [0 0 1 1]);
  patch(ax, [x, fliplr(x)], [y, 0 * y], [1 0 0], 'FaceAlpha', faceAlpha, 'EdgeColor', 'none');
  axis(ax, lim);
  axis(ax, 'off');
  F = getframe(f);
  wrong = 0;
  insideColors = zeros(nnz(expected & ~nearBoundary), 3);
  inside = 0;
  for k = 1:numel(xq)
    if nearBoundary(k)
      continue;
    end
    rgb = pixelAt(F, lim, xq(k), yq(k));
    if expected(k)
      inside = inside + 1;
      insideColors(inside, :) = rgb;
      wrong = wrong + isWhite(rgb);
    else
      wrong = wrong + ~isWhite(rgb);
    end
  end
  asserts.isequal(wrong, 0);
  % One blend everywhere: no darker band where triangles would overlap.
  asserts.istrue(all(max(insideColors, [], 1) - min(insideColors, [], 1) <= 3));
  asserts.isapprox(mean(insideColors(:, 2)), 255 * (1 - faceAlpha), 3);
  close(f);
end
%=============================================================================
% L shape (opaque and translucent), chevron, interpolated colors.
lim = [-0.5 8.5 -0.5 2.5];
f = newFrame();
ax = axes('Parent', f, 'Position', [0 0 1 1]);
patch(ax, [0 2 2 1 1 0], [0 0 1 1 2 2], 'r', 'EdgeColor', 'none');
patch(ax, [3 5 5 4 4 3], [0 0 1 1 2 2], 'b', 'FaceAlpha', 0.3, 'EdgeColor', 'none');
patch(ax, 'Faces', [1 2 3 4], 'Vertices', [6 0; 8 1; 6 2; 7 1], 'FaceColor', 'g', 'EdgeColor', 'none');
axis(ax, lim);
axis(ax, 'off');
F = getframe(f);
asserts.isequal(pixelAt(F, lim, 0.5, 0.5), [255 0 0]);
asserts.isequal(pixelAt(F, lim, 1.5, 0.5), [255 0 0]);
asserts.isequal(pixelAt(F, lim, 0.5, 1.5), [255 0 0]);
asserts.istrue(isWhite(pixelAt(F, lim, 1.5, 1.5)));
asserts.isapprox(pixelAt(F, lim, 3.5, 1.5), pixelAt(F, lim, 4.5, 0.5), 2);
asserts.istrue(isWhite(pixelAt(F, lim, 4.5, 1.5)));
asserts.isequal(pixelAt(F, lim, 7.3, 1), [0 255 0]);
asserts.istrue(isWhite(pixelAt(F, lim, 6.5, 1)));
close(f);
%=============================================================================
lim = [-0.5 2.5 -0.5 2.5];
f = newFrame();
ax = axes('Parent', f, 'Position', [0 0 1 1]);
patch(ax, [0 2 2 1 1 0], [0 0 1 1 2 2], [1 2 3 4 5 6], 'FaceColor', 'interp', 'EdgeColor', 'none');
axis(ax, lim);
axis(ax, 'off');
F = getframe(f);
asserts.istrue(~isWhite(pixelAt(F, lim, 1.5, 0.5)));
asserts.istrue(~isWhite(pixelAt(F, lim, 0.5, 1.5)));
asserts.istrue(isWhite(pixelAt(F, lim, 1.5, 1.5)));
close(f);
%=============================================================================
% Self-intersecting outlines: even-odd rule.
lim = [-0.5 8 -1.5 1.5];
t = (0:4) * 4 * pi / 5 + pi / 2;
f = newFrame();
ax = axes('Parent', f, 'Position', [0 0 1 1]);
patch(ax, [0 2 2 0], [-1 1 -1 1], 'm', 'EdgeColor', 'none');
patch(ax, 4 + cos(t), sin(t), 'm', 'EdgeColor', 'none');
patch(ax, 6.5 + cos(t), sin(t), 'm', 'FaceAlpha', 0.4, 'EdgeColor', 'none');
axis(ax, lim);
axis(ax, 'off');
F = getframe(f);
% Bow tie: both lobes, nothing above or below the crossing.
asserts.isequal(pixelAt(F, lim, 0.3, 0), [255 0 255]);
asserts.isequal(pixelAt(F, lim, 1.7, 0), [255 0 255]);
asserts.istrue(isWhite(pixelAt(F, lim, 1, 0.6)));
asserts.istrue(isWhite(pixelAt(F, lim, 1, -0.6)));
% Pentagram: the five points are filled, the center (wound twice) is not.
for c = [4, 6.5]
  asserts.istrue(isWhite(pixelAt(F, lim, c, 0)));
  for k = 0:4
    a = pi / 2 + k * 2 * pi / 5;
    asserts.istrue(~isWhite(pixelAt(F, lim, c + 0.7 * cos(a), 0.7 * sin(a))));
  end
end
close(f);
%=============================================================================
% An outline going twice around: the inner disc is wound twice, so unfilled.
lim = [-2.5 2.5 -2.5 2.5];
a = linspace(0, 4 * pi, 200);
r = [2 * ones(1, 100), ones(1, 100)];
f = newFrame();
ax = axes('Parent', f, 'Position', [0 0 1 1]);
patch(ax, r .* cos(a), r .* sin(a), 'c', 'EdgeColor', 'none');
axis(ax, lim);
axis(ax, 'off');
F = getframe(f);
asserts.istrue(isWhite(pixelAt(F, lim, 0, 0)));
asserts.istrue(isWhite(pixelAt(F, lim, -0.5, 0.3)));
asserts.isequal(pixelAt(F, lim, -1.5, 0), [0 255 255]);
asserts.isequal(pixelAt(F, lim, 0, 1.5), [0 255 255]);
asserts.isequal(pixelAt(F, lim, 0, -1.5), [0 255 255]);
close(f);
%=============================================================================
% The browser mesh carries the same triangulation: the chevron's notch is not
% covered by a triangle.
f = figure('Visible', 'off');
patch('Faces', [1 2 3 4], 'Vertices', [0 0; 2 1; 0 2; 1 1], 'FaceColor', 'g', 'EdgeColor', 'none');
dl = jsondecode(nelson.graphics.internal.webDisplayList(f));
asserts.istrue(isfield(dl, 'webglMeshes'));
triangles = sort(reshape(double(dl.webglMeshes(1).triangleIndices), 3, []), 1)';
asserts.isequal(size(triangles, 1), 2);
asserts.istrue(~ismember([0 1 2], triangles, 'rows'));
close(f);
%=============================================================================
