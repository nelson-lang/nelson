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
% A dense solid curve reaches the page thinned to what its pixel columns show.
n = 50000;
x = linspace(0, 10, n);
y = sin(3 * x) + 0.3 * cos(977 * x);
f = figure('Visible', 'off');
h = plot(x, y);
thinned = curvePoints(f);
assert_isequal(numel(thinned), 1);
thinned = thinned{1};
assert_istrue(size(thinned, 2) < n / 5);
% A dashed curve is sent whole: it gives the pixels to compare with.
set(h, 'LineStyle', '--');
whole = curvePoints(f);
whole = whole{1};
assert_isequal(size(whole, 2), n);
assert_isapprox(thinned(:, 1), whole(:, 1), 1e-6);
assert_isapprox(thinned(:, end), whole(:, end), 1e-6);
% Same lowest and highest pixel in every column of half a pixel.
[columnsThinned, lowThinned, highThinned] = columnExtent(thinned);
[columnsWhole, lowWhole, highWhole] = columnExtent(whole);
assert_isequal(columnsThinned, columnsWhole);
assert_isapprox(lowThinned, lowWhole, 1e-6);
assert_isapprox(highThinned, highWhole, 1e-6);
% The data of the object is untouched.
assert_isequal(get(h, 'YData'), y);
assert_isequal(numel(get(h, 'XData')), n);
close(f);
%=============================================================================
% A hole in the data still splits the curve.
f = figure('Visible', 'off');
y(20000:21000) = NaN;
plot(x, y);
parts = curvePoints(f);
assert_isequal(numel(parts), 2);
close(f);
%=============================================================================
% A short curve is sent point for point.
f = figure('Visible', 'off');
plot(linspace(0, 1, 500), rand(1, 500));
parts = curvePoints(f);
assert_isequal(size(parts{1}, 2), 500);
close(f);
%=============================================================================
function parts = curvePoints(f)
  % Pixel points, 2-by-n, of every curve drawn as a child of the axes.
  frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
  parts = {};
  for k = 1:numel(frame.primitives)
    p = frame.primitives{k};
    if strcmp(p.kind, 'polyline') && isfield(p, 'part') && p.part == 11
      values = typecast(uint8(nelson.io.base64decode(p.pointsB64)), 'single');
      parts{end + 1} = reshape(double(values), 2, []);
    end
  end
end
%=============================================================================
function [columns, low, high] = columnExtent(points)
  % Lowest and highest ordinate of the points of each column, two columns per pixel.
  [columns, ~, index] = unique(floor(points(1, :) * 2));
  low = accumarray(index(:), points(2, :)', [], @min);
  high = accumarray(index(:), points(2, :)', [], @max);
end
%=============================================================================
