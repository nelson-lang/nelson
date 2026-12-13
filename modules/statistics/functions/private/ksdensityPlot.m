%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function ksdensityPlot(parent, points, density, plotFcn)
  % a curve for vector data; a surface, contour or markers for two-column data
  target = {};
  if ~isempty(parent)
    target = {parent};
  end
  if isempty(plotFcn)
    plot(target{:}, points, density);
    return
  end
  x = double(points(:, 1));
  y = double(points(:, 2));
  z = double(density(:));
  if strcmp(plotFcn, 'plot3') || isa(points, 'single') || numel(x) < 3 || rank([x - x(1), y - y(1)]) < 2
    % single values and points on a line are not interpolated: they are drawn as markers
    plot3(target{:}, x, y, z, 'x');
    return
  end
  [gx, gy] = meshgrid(linspace(min(x), max(x), 100), linspace(min(y), max(y), 100));
  gz = resampleLocal(x, y, z, gx, gy);
  switch plotFcn
    case 'contour'
      contour(target{:}, gx, gy, gz);
    case 'surfc'
      surfc(target{:}, gx, gy, gz);
    otherwise
      surf(target{:}, gx, gy, gz);
  end
end
%=============================================================================
function gz = resampleLocal(x, y, z, gx, gy)
  % linear interpolation on the plot grid; values on a full rectangular grid are split in triangles
  [ux, ~, ix] = unique(x);
  [uy, ~, iy] = unique(y);
  cells = sub2ind([numel(uy), numel(ux)], iy, ix);
  if numel(x) == numel(ux) * numel(uy) && numel(unique(cells)) == numel(x)
    values = zeros(numel(uy), numel(ux));
    values(cells) = z;
    gz = triangleLinearLocal(ux, uy, values, gx, gy);
  else
    gz = griddata(x, y, z, gx, gy);
  end
end
%=============================================================================
function gz = triangleLinearLocal(ux, uy, values, gx, gy)
  % each cell is cut along its diagonal from the lower right to the upper left corner
  u = interp1(ux, 1:numel(ux), gx);
  v = interp1(uy, 1:numel(uy), gy);
  i = min(floor(u), numel(ux) - 1);
  j = min(floor(v), numel(uy) - 1);
  a = u - i;
  b = v - j;
  rows = size(values, 1);
  f00 = values(j + (i - 1) * rows);
  f10 = values(j + i * rows);
  f01 = values(j + 1 + (i - 1) * rows);
  f11 = values(j + 1 + i * rows);
  gz = f11 + (1 - a) .* (f01 - f11) + (1 - b) .* (f10 - f11);
  lower = a + b <= 1;
  gz(lower) = f00(lower) + a(lower) .* (f10(lower) - f00(lower)) + b(lower) .* (f01(lower) - f00(lower));
end
%=============================================================================
