%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [idx, bary] = tsearchn(points, tri, query)
  narginchk(3, 3);
  points = double(points);
  tri = double(tri);
  query = double(query);
  if size(query, 2) ~= size(points, 2) && size(query, 1) == size(points, 2)
    query = query.';
  end
  if size(query, 2) ~= size(points, 2)
    error('Nelson:geometry:queryPointsSameNumberColumnsPoints', ...
      '%s must have the same number of columns as points.', 'Query points');
  end
  nq = size(query, 1);
  [ns, nv] = size(tri);
  idx = NaN(nq, 1);
  bary = NaN(nq, nv);
  if nq > 0 && ns > 0
    [idx, bary] = search(points, tri, query, idx, bary);
  end
end
%=============================================================================
function [idx, bary] = search(points, tri, query, idx, bary)
  % A query lies in a simplex when all its barycentric coordinates are above -tol, so
  % it lies in the bounding box of the simplex widened by slack. When several simplices
  % contain a query, the last one is kept.
  nq = size(query, 1);
  [ns, nv] = size(tri);
  nd = size(points, 2);
  tol = 1e4 * eps * nv;
  [lo, hi] = simplexBoxes(points, tri, tol);
  square = (nv == nd + 1);
  % every search computes the coordinates from the same inverse edge matrices, so a
  % query gets the same result alone or with others
  inverse = [];
  if square
    inverse = edgeInverses(points, tri);
  end
  % building the grid costs about as much as testing a few queries against every box
  if square && nd <= 3 && nq > 8 && nq >= ns / 8
    [idx, bary, done] = searchByGrid(points, tri, inverse, query, lo, hi, tol, idx, bary);
    if done
      return
    end
  end
  % the queries sorted on their first coordinate give, for each simplex, the range of
  % queries that can fall in its box
  [sortedQueries, order] = sort(query(:, 1));
  first = countBelow(sortedQueries, lo(:, 1), true) + 1;
  last = countBelow(sortedQueries, hi(:, 1), false);
  active = find(last >= first);
  if square && numel(active) <= nq
    [idx, bary] = searchBySimplex(points, tri, inverse, query, lo, hi, order, first, last, active, tol, idx, bary);
  else
    [idx, bary] = searchByQuery(points, tri, inverse, query, lo, hi, tol, idx, bary);
  end
end
%=============================================================================
function [lo, hi] = simplexBoxes(points, tri, tol)
  [ns, nv] = size(tri);
  nd = size(points, 2);
  lo = zeros(ns, nd);
  hi = zeros(ns, nd);
  for d = 1:nd
    coord = reshape(points(tri, d), ns, nv);
    lo(:, d) = min(coord, [], 2);
    hi(:, d) = max(coord, [], 2);
  end
  slack = nv * tol * (hi - lo) + 8 * eps * max(abs(lo), abs(hi));
  lo = lo - slack;
  hi = hi + slack;
end
%=============================================================================
function [idx, bary, done] = searchByGrid(points, tri, inverse, query, lo, hi, tol, idx, bary)
  % each query tests the simplices whose box meets its cell of a regular grid, in
  % increasing order, so that the last simplex containing it is kept
  [queryCell, cellStart, cellCount, simplexList, done] = gridCandidates(points, lo, hi, query);
  if ~done
    return
  end
  origin = points(tri(:, 1), :);
  count = zeros(size(queryCell));
  count(queryCell > 0) = cellCount(queryCell(queryCell > 0));
  queries = find(count > 0);
  block = floor((cumsum(count(queries)) - 1) / 2 ^ 18);
  for b = unique(block)'
    q = queries(block == b);
    n = count(q);
    pairQuery = repelem(q, n, 1);
    position = repelem(cellStart(queryCell(q)) - cumsum(n) + n, n, 1) + (1:sum(n))';
    pairSimplex = simplexList(position);
    pts = query(pairQuery, :);
    keep = all(lo(pairSimplex, :) <= pts, 2) & all(hi(pairSimplex, :) >= pts, 2);
    pairQuery = pairQuery(keep);
    pairSimplex = pairSimplex(keep);
    lambda = barycentric(pts(keep, :) - origin(pairSimplex, :), inverse(pairSimplex, :));
    inside = all(lambda > -tol, 2);
    % with repeated indices the last assignment wins, which is the last simplex
    idx(pairQuery(inside)) = pairSimplex(inside);
    bary(pairQuery(inside), :) = lambda(inside, :);
  end
end
%=============================================================================
function [queryCell, cellStart, cellCount, simplexList, done] = gridCandidates(points, lo, hi, query)
  % grid of about as many cells as simplices (a quarter in 3-D), with cell bounds at
  % quantiles of the point coordinates along each axis so that dense regions get small
  % cells; queryCell is 0 for a query outside the union of the boxes, and simplexList
  % holds the simplices of each cell in increasing order, from cellStart(c) + 1 to
  % cellStart(c) + cellCount(c)
  [ns, nd] = size(lo);
  queryCell = [];
  cellStart = [];
  cellCount = [];
  simplexList = [];
  valid = all(isfinite(lo) & isfinite(hi), 2);
  done = any(valid);
  if ~done
    return
  end
  low = min(lo(valid, :), [], 1);
  high = max(hi(valid, :), [], 1);
  % boxes of tetrahedra overlap more than boxes of triangles, so fewer cells are used
  share = [1, 1, 0.25];
  perAxis = ceil((share(nd) * ns) ^ (1 / nd));
  bounds = cell(1, nd);
  cells = ones(1, nd);
  first = zeros(ns, nd);
  span = zeros(ns, nd);
  for d = 1:nd
    coordinates = sort(points(isfinite(points(:, d)), d));
    bounds{d} = unique(coordinates(max(1, round((1:perAxis - 1) * numel(coordinates) / perAxis))));
    cells(d) = numel(bounds{d}) + 1;
    first(:, d) = countBelow(bounds{d}, lo(:, d), false);
    span(:, d) = countBelow(bounds{d}, hi(:, d), false) - first(:, d) + 1;
  end
  span(~valid, :) = 0;
  count = prod(span, 2);
  total = sum(count);
  done = total <= 32 * ns + 2 ^ 16;
  if ~done
    return
  end
  % one (cell, simplex) pair for each cell met by each box
  simplex = repelem((1:ns)', count, 1);
  offset = (0:total - 1)' - repelem(cumsum(count) - count, count, 1);
  cellIndex = zeros(total, 1);
  stride = cumprod([1, cells(1:end - 1)]);
  for d = 1:nd
    width = span(simplex, d);
    cellIndex = cellIndex + (first(simplex, d) + mod(offset, width)) * stride(d);
    offset = floor(offset ./ width);
  end
  key = sort(cellIndex * ns + simplex - 1);
  simplexList = mod(key, ns) + 1;
  cellCount = accumarray(floor(key / ns) + 1, 1, [prod(cells), 1]);
  cellStart = cumsum(cellCount) - cellCount;
  inGrid = all(query >= low & query <= high, 2);
  queryCell = zeros(size(query, 1), 1);
  where = zeros(nnz(inGrid), nd);
  for d = 1:nd
    where(:, d) = countBelow(bounds{d}, query(inGrid, d), false);
  end
  queryCell(inGrid) = where * stride.' + 1;
end
%=============================================================================
function inverse = edgeInverses(points, tri)
  % rows of the inverse of each edge matrix [V2 - V1, ..., Vn - V1], one row after the
  % other; a flat simplex, with a reciprocal condition number below eps, gets NaN
  nd = size(points, 2);
  origin = points(tri(:, 1), :);
  e = cell(1, nd);
  edgeNorm = 0;
  for j = 1:nd
    e{j} = points(tri(:, j + 1), :) - origin;
    edgeNorm = max(edgeNorm, sum(abs(e{j}), 2));
  end
  if nd == 1
    inverse = 1 ./ e{1};
  elseif nd == 2
    determinant = e{1}(:, 1) .* e{2}(:, 2) - e{2}(:, 1) .* e{1}(:, 2);
    inverse = [e{2}(:, 2), -e{2}(:, 1), -e{1}(:, 2), e{1}(:, 1)] ./ determinant;
  elseif nd == 3
    c1 = cross(e{2}, e{3}, 2);
    c2 = cross(e{3}, e{1}, 2);
    c3 = cross(e{1}, e{2}, 2);
    inverse = [c1, c2, c3] ./ sum(e{1} .* c1, 2);
  else
    inverse = generalInverses(e);
  end
  inverseNorm = 0;
  for k = 1:nd
    inverseNorm = max(inverseNorm, sum(abs(inverse(:, k:nd:end)), 2));
  end
  flat = ~(1 ./ (edgeNorm .* inverseNorm) >= eps);
  inverse(flat, :) = NaN;
end
%=============================================================================
function inverse = generalInverses(e)
  nd = numel(e);
  ns = size(e{1}, 1);
  inverse = NaN(ns, nd * nd);
  for s = 1:ns
    edges = zeros(nd, nd);
    for j = 1:nd
      edges(:, j) = e{j}(s, :).';
    end
    if rcond(edges) >= eps
      inverse(s, :) = reshape(inv(edges).', 1, []);
    end
  end
end
%=============================================================================
function lambda = barycentric(delta, inverse)
  % coordinates of the points delta, relative to the first vertex, in the simplices of
  % the inverse edge matrices; inverse may also be a single row for all the points
  nd = size(delta, 2);
  relative = zeros(size(delta));
  for j = 1:nd
    for k = 1:nd
      relative(:, j) = relative(:, j) + delta(:, k) .* inverse(:, (j - 1) * nd + k);
    end
  end
  lambda = [1 - sum(relative, 2), relative];
end
%=============================================================================
function [idx, bary] = searchBySimplex(points, tri, inverse, query, lo, hi, order, first, last, active, tol, idx, bary)
  % simplices from the last one, each query keeping the first that contains it
  for s = flipud(active)'
    candidates = order(first(s):last(s));
    candidates = candidates(isnan(idx(candidates)));
    pts = query(candidates, :);
    candidates = candidates(all(lo(s, :) <= pts, 2) & all(hi(s, :) >= pts, 2));
    if isempty(candidates)
      continue
    end
    % coordinates relative to the first vertex do not depend on a translation of the points
    lambda = barycentric(query(candidates, :) - points(tri(s, 1), :), inverse(s, :));
    inside = all(lambda > -tol, 2);
    idx(candidates(inside)) = s;
    bary(candidates(inside), :) = lambda(inside, :);
  end
end
%=============================================================================
function [idx, bary] = searchByQuery(points, tri, inverse, query, lo, hi, tol, idx, bary)
  % few queries: each one tests, from the last one, the simplices whose box contains it
  for q = 1:size(query, 1)
    pt = query(q, :);
    candidates = find(all(lo <= pt, 2) & all(hi >= pt, 2));
    for s = flipud(candidates)'
      if isempty(inverse)
        lambda = simplexBarycentric(points(tri(s, :), :), pt);
      else
        lambda = barycentric(pt - points(tri(s, 1), :), inverse(s, :));
      end
      if all(lambda > -tol)
        idx(q) = s;
        bary(q, :) = lambda;
        break
      end
    end
  end
end
%=============================================================================
function count = countBelow(sortedValues, thresholds, strict)
  % number of sorted values below each threshold, or at most equal to it when
  % strict is false; a stable sort keeps the first array before equal values of
  % the second one, and NaN values sort last
  m = numel(thresholds);
  if strict
    [~, merged] = sort([thresholds(:); sortedValues(:)]);
    isThreshold = merged <= m;
    thresholdIndex = merged(isThreshold);
  else
    [~, merged] = sort([sortedValues(:); thresholds(:)]);
    isThreshold = merged > numel(sortedValues);
    thresholdIndex = merged(isThreshold) - numel(sortedValues);
  end
  count = zeros(m, 1);
  count(thresholdIndex) = find(isThreshold) - (1:m)';
end
%=============================================================================
function lambda = simplexBarycentric(simplex, point)
  a = [simplex, ones(size(simplex, 1), 1)];
  rhs = [point, 1].';
  lambda = (a.' \ rhs).';
end
%=============================================================================
