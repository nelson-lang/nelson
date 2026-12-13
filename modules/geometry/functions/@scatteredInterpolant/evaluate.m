%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function vq = evaluate(obj, varargin)
  [query, outSize] = parseQuery(varargin{:});
  if isempty(obj.Triangulation)
    vq = [];
    return
  end
  extrapolation = obj.ExtrapolationMethod;
  vq = NaN(size(query, 1), 1);
  if strcmp(obj.Method, 'nearest') && strcmp(extrapolation, 'nearest')
    % every query but NaN takes its nearest point, inside or outside the convex hull
    found = ~any(isnan(query), 2);
    vq(found) = obj.Values(nearestPoint(obj.Points, query(found, :)));
    vq = reshapeResult(vq, outSize);
    return
  end
  [simplexId, bary] = tsearchn(obj.Points, obj.Triangulation, query);
  inside = ~isnan(simplexId);
  % the simplex search also accepts queries just outside a simplex: those outside the convex hull are outside
  [beyond, onHull] = scatteredInterpolant.outsideHull(obj.Points, obj.Triangulation, query(inside, :));
  interior = inside;
  interior(inside) = ~beyond & ~onHull;
  inside(inside) = ~beyond;
  outside = ~inside & ~any(isnan(query), 2);
  if strcmp(obj.Method, 'nearest')
    vq(inside) = obj.Values(nearestPoint(obj.Points, query(inside, :)));
  elseif any(inside)
    vq = interpolate(obj, query, simplexId, bary, inside, interior, vq);
  end
  if any(outside) && ~strcmp(extrapolation, 'none')
    vq(outside) = extrapolate(obj, extrapolation, query(outside, :));
  end
  vq = reshapeResult(vq, outSize);
end
%=============================================================================
function vq = interpolate(obj, query, simplexId, bary, inside, interior, vq)
  % each value is the barycentric combination of the values at its simplex vertices
  ids = obj.Triangulation(simplexId(inside), :);
  vq(inside) = sum(bary(inside, :) .* reshape(obj.Values(ids(:)), size(ids)), 2);
  if strcmp(obj.Method, 'natural')
    vq = naturalNeighbor(obj, query, simplexId, interior, vq);
  end
end
%=============================================================================
function vq = naturalNeighbor(obj, query, simplexId, interior, vq)
  % Sibson values strictly inside the convex hull: a query on the hull keeps its linear value,
  % a query at a data point takes its value
  rows = find(interior);
  ids = obj.Triangulation(simplexId(rows), :);
  atPoint = false(numel(rows), 1);
  for k = 1:size(ids, 2)
    same = all(query(rows, :) == obj.Points(ids(:, k), :), 2);
    vq(rows(same)) = obj.Values(ids(same, k));
    atPoint = atPoint | same;
  end
  rows = rows(~atPoint);
  sibson = naturalNeighborValues(obj.Points, obj.Triangulation, obj.Values, query(rows, :), simplexId(rows));
  found = isfinite(sibson);
  vq(rows(found)) = sibson(found);
end
%=============================================================================
function vq = extrapolate(obj, extrapolation, query)
  if strcmp(extrapolation, 'nearest')
    vq = obj.Values(nearestPoint(obj.Points, query));
  else
    vq = linearExtrapolation(obj.Points, obj.Triangulation, obj.Values, query);
  end
end
%=============================================================================
function vq = linearExtrapolation(points, tri, values, query)
  % value at the nearest point of the convex hull, plus the gradient interpolated there
  % from the hull vertices times the offset to the query
  facets = hullFacets(points, tri);
  gradients = hullGradients(points, tri, values, facets);
  [nq, nd] = size(query);
  nf = size(facets, 1);
  best = zeros(nq, 1);
  weights = zeros(nq, nd);
  blockSize = max(1, floor(2 ^ 18 / nf));
  for first = 1:blockSize:nq
    rows = (first:min(first + blockSize - 1, nq))';
    m = numel(rows);
    pairQuery = repmat(rows, nf, 1);
    pairFacet = reshape(repmat(1:nf, m, 1), [], 1);
    corners = cell(1, nd);
    for i = 1:nd
      corners{i} = points(facets(pairFacet, i), :);
    end
    if nd == 2
      [bary, squared] = closestOnSegments(corners{:}, query(pairQuery, :));
    else
      [bary, squared] = closestOnTriangles(corners{:}, query(pairQuery, :));
    end
    [~, index] = min(reshape(squared, m, nf), [], 2);
    best(rows) = index;
    weights(rows, :) = bary((index - 1) * m + (1:m)', :);
  end
  ids = facets(best, :);
  vq = sum(weights .* reshape(values(ids(:)), size(ids)), 2);
  nearest = zeros(nq, nd);
  slope = zeros(nq, nd);
  for i = 1:nd
    nearest = nearest + weights(:, i) .* points(ids(:, i), :);
    slope = slope + weights(:, i) .* gradients(ids(:, i), :);
  end
  vq = vq + sum((query - nearest) .* slope, 2);
end
%=============================================================================
function [bary, squared] = closestOnSegments(a, b, q)
  ab = b - a;
  t = min(max(sum((q - a) .* ab, 2) ./ sum(ab .* ab, 2), 0), 1);
  bary = [1 - t, t];
  squared = sum((q - a - t .* ab) .^ 2, 2);
end
%=============================================================================
function [bary, squared] = closestOnTriangles(a, b, c, q)
  % barycentric coordinates of the nearest point of each triangle: the vertex, edge and
  % interior regions are set from the last to the first, so that the first one that holds wins
  ab = b - a;
  ac = c - a;
  d1 = sum(ab .* (q - a), 2);
  d2 = sum(ac .* (q - a), 2);
  d3 = sum(ab .* (q - b), 2);
  d4 = sum(ac .* (q - b), 2);
  d5 = sum(ab .* (q - c), 2);
  d6 = sum(ac .* (q - c), 2);
  va = d3 .* d6 - d5 .* d4;
  vb = d5 .* d2 - d1 .* d6;
  vc = d1 .* d4 - d3 .* d2;
  total = va + vb + vc;
  bary = [va ./ total, vb ./ total, vc ./ total];
  bary = setRegion(bary, va <= 0 & d4 >= d3 & d5 >= d6, 2, 3, (d4 - d3) ./ ((d4 - d3) + (d5 - d6)));
  bary = setRegion(bary, vb <= 0 & d2 >= 0 & d6 <= 0, 1, 3, d2 ./ (d2 - d6));
  bary = setRegion(bary, d6 >= 0 & d5 <= d6, 1, 3, 1);
  bary = setRegion(bary, vc <= 0 & d1 >= 0 & d3 <= 0, 1, 2, d1 ./ (d1 - d3));
  bary = setRegion(bary, d3 >= 0 & d4 <= d3, 1, 2, 1);
  bary = setRegion(bary, d1 <= 0 & d2 <= 0, 1, 2, 0);
  nearest = bary(:, 1) .* a + bary(:, 2) .* b + bary(:, 3) .* c;
  squared = sum((q - nearest) .^ 2, 2);
end
%=============================================================================
function bary = setRegion(bary, rows, from, to, fraction)
  % points of the segment between vertices from and to, at the given fraction toward to
  t = fraction;
  if isscalar(t)
    t = repmat(t, size(bary, 1), 1);
  end
  bary(rows, :) = 0;
  bary(rows, from) = 1 - t(rows);
  bary(rows, to) = t(rows);
end
%=============================================================================
function gradients = hullGradients(points, tri, values, facets)
  % slope of the values at each vertex of the convex hull, fitted by weighted least squares
  % on its Delaunay neighbors; the other rows stay zero
  [n, nd] = size(points);
  gradients = zeros(n, nd);
  centers = [];
  if nd == 2
    centers = circumcenters(points, tri);
  end
  for k = unique(facets(:)).'
    [rows, ~] = find(tri == k);
    neighbors = setdiff(tri(rows, :), k);
    neighbors = neighbors(:);
    offsets = points(neighbors, :) - points(k, :);
    if nd == 2
      weights = naturalNeighborWeights(points, tri, centers, rows, k, neighbors, facets);
    else
      weights = sum(offsets .^ 2, 2) .^ -1.5;
    end
    gradients(k, :) = fittedSlope(offsets, values(neighbors) - values(k), weights);
  end
end
%=============================================================================
function weights = naturalNeighborWeights(points, tri, centers, rows, k, neighbors, facets)
  % Sibson weights of the natural neighbors of a point that leaves vertex k inward along
  % the bisector u of its hull angle: the integral of u.(y - p_k) over the part of the
  % Voronoi edge between k and j on the inner side of p_k, divided by |p_j - p_k|^3
  p = points(k, :);
  u = innerDirection(points, k, facets);
  weights = zeros(numel(neighbors), 1);
  for jj = 1:numel(neighbors)
    j = neighbors(jj);
    shared = rows(any(tri(rows, :) == j, 2));
    height = (centers(shared, :) - p) * u.';
    offset = points(j, :) - p;
    if numel(shared) == 2
      len = norm(centers(shared(1), :) - centers(shared(2), :));
      integral = segmentIntegral(len, height(1), height(2));
    else
      third = setdiff(tri(shared, :), [k, j]);
      integral = rayIntegral(height, offset, points(third, :) - p, u);
    end
    weights(jj) = integral / norm(offset) ^ 3;
  end
  weights(~isfinite(weights)) = 0;
end
%=============================================================================
function integral = rayIntegral(height, offset, thirdOffset, u)
  % the Voronoi edge of a hull edge is a ray along its outward normal, away from the third
  % vertex of its triangle; integral of the height above the inner side over the ray part on it
  normal = [offset(2), -offset(1)] / norm(offset);
  if normal * thirdOffset.' > 0
    normal = -normal;
  end
  descent = -(normal * u.');
  integral = 0;
  if height > 0 && descent > 0
    integral = height ^ 2 / (2 * descent);
  end
end
%=============================================================================
function integral = segmentIntegral(len, h1, h2)
  % integral of a linear function over the part of a segment where it is positive
  if h1 >= 0 && h2 >= 0
    integral = len * (h1 + h2) / 2;
  elseif h1 <= 0 && h2 <= 0
    integral = 0;
  else
    high = max(h1, h2);
    integral = len * high ^ 2 / (2 * (high - min(h1, h2)));
  end
end
%=============================================================================
function u = innerDirection(points, k, facets)
  % bisector of the hull angle at vertex k, or the inner normal of a straight hull angle
  p = points(k, :);
  edges = facets(any(facets == k, 2), :);
  adjacent = setdiff(edges(:), k);
  inner = mean(points, 1) - p;
  u = inner;
  if numel(adjacent) == 2
    e1 = points(adjacent(1), :) - p;
    e2 = points(adjacent(2), :) - p;
    bisector = e1 / norm(e1) + e2 / norm(e2);
    if norm(bisector) > sqrt(eps)
      u = bisector;
    else
      u = [-e1(2), e1(1)];
      if u * inner.' < 0
        u = -u;
      end
    end
  end
  u = u / norm(u);
end
%=============================================================================
function slope = fittedSlope(offsets, differences, weights)
  % weighted least squares slope; the neighbors with zero weight are dropped, and
  % inverse square distance weights replace weights that do not fix the slope
  keep = weights > 0;
  [slope, solved] = solveSlope(offsets(keep, :), differences(keep), weights(keep));
  if ~solved
    [slope, solved] = solveSlope(offsets, differences, 1 ./ sum(offsets .^ 2, 2));
  end
  if ~solved
    slope = zeros(1, size(offsets, 2));
  end
end
%=============================================================================
function [slope, solved] = solveSlope(offsets, differences, weights)
  nd = size(offsets, 2);
  slope = zeros(1, nd);
  normal = offsets.' * (weights .* offsets);
  solved = size(offsets, 1) >= nd && rcond(normal) > 1e-12;
  if solved
    slope = (normal \ (offsets.' * (weights .* differences))).';
  end
end
%=============================================================================
function centers = circumcenters(points, tri)
  a = points(tri(:, 1), :);
  ab = points(tri(:, 2), :) - a;
  ac = points(tri(:, 3), :) - a;
  twiceArea = 2 * (ab(:, 1) .* ac(:, 2) - ab(:, 2) .* ac(:, 1));
  nb = sum(ab .^ 2, 2);
  nc = sum(ac .^ 2, 2);
  centers = a + [ac(:, 2) .* nb - ab(:, 2) .* nc, ab(:, 1) .* nc - ac(:, 1) .* nb] ./ twiceArea;
end
%=============================================================================
function ids = nearestPoint(points, query)
  % index of the nearest sample point, the last one among equally near points;
  % squared distances to blocks of queries, with at most 2^20 of them at once
  n = size(points, 1);
  ids = zeros(size(query, 1), 1);
  reversed = points(end:-1:1, :);
  blockSize = max(1, floor(2 ^ 20 / max(1, n)));
  for first = 1:blockSize:size(query, 1)
    block = first:min(first + blockSize - 1, size(query, 1));
    squared = 0;
    for d = 1:size(points, 2)
      delta = reversed(:, d) - query(block, d).';
      squared = squared + delta .* delta;
    end
    [~, k] = min(squared, [], 1);
    ids(block) = n + 1 - k;
  end
end
%=============================================================================
function [query, outSize] = parseQuery(varargin)
  if length(varargin) == 1
    % Single point-matrix form F(P): P is Npts-by-ndim, result stays a column.
    query = double(varargin{1});
    outSize = [];
  else
    % One array per coordinate: every coordinate argument shares the query
    % shape, and the result is returned with that same shape.
    outSize = size(varargin{1});
    query = zeros(numel(varargin{1}), length(varargin));
    for k = 1:length(varargin)
      coord = double(varargin{k});
      if ~isequal(size(coord), outSize)
        error('Nelson:scatteredInterpolant:sizeMismatch', ...
          _('The query coordinate arrays must all have the same size.'));
      end
      query(:, k) = coord(:);
    end
  end
end
%=============================================================================
function vq = reshapeResult(vq, outSize)
  if ~isempty(outSize)
    vq = reshape(vq, outSize);
  end
end
%=============================================================================
