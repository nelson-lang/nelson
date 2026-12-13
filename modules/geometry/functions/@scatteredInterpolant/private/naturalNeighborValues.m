%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function vq = naturalNeighborValues(points, tri, values, query, simplexId)
  % Sibson natural neighbor interpolation of queries strictly inside the convex hull, each one
  % in its simplex simplexId. The weight of a data point is the volume that the Voronoi cell
  % of the query takes from the cell of that point. This piece is bounded by Voronoi faces
  % of the point, whose vertices are the circumcenters of the simplices with the query inside
  % their circumsphere, and by the bisector of the query and the point; its volume is summed
  % over these faces as signed simplices from the query, so no circumcenter of a simplex
  % flattened by the query is needed. A non-finite result is left to the caller.
  nq = size(query, 1);
  vq = zeros(nq, 1);
  if nq == 0
    return
  end
  [tri, neighbors, centers, radii] = delaunayData(points, tri);
  keys = cavityKeys(query, simplexId, neighbors, centers, radii);
  ns = size(tri, 1);
  owner = floor((keys - 1) / ns) + 1;
  simplex = keys - (owner - 1) * ns;
  if size(points, 2) == 2
    [weights, vertices] = planeWeights(points, tri, neighbors, centers, keys, query, owner, simplex);
  else
    [weights, vertices] = spaceWeights(points, tri, neighbors, centers, keys, query, owner, simplex);
  end
  owner = repmat(owner, size(weights, 2), 1);
  total = accumarray(owner, weights(:), [nq, 1]);
  vq = accumarray(owner, weights(:) .* reshape(values(vertices), [], 1), [nq, 1]) ./ total;
end
%=============================================================================
function [weights, vertices] = planeWeights(points, tri, neighbors, centers, keys, query, owner, simplex)
  % twice the signed area of each piece, one column per simplex vertex, from the edges of the
  % piece: Voronoi edges between circumcenters, ends on the boundary of the region of the
  % simplices around the query, and the bisector of the query, split at the middle point
  ns = size(tri, 1);
  np = numel(owner);
  vertices = tri(simplex, :);
  q = query(owner, :);
  c = centers(simplex, :) - q;
  [p, inside, g] = facetData(points, vertices, neighbors(simplex, :), owner, keys, ns, q);
  weights = zeros(np, 3);
  for a = 1:3
    ix = mod(a, 3) + 1;
    iy = mod(a + 1, 3) + 1;
    half = p{a} / 2;
    w = zeros(np, 1);
    % the edge toward y is opposite x, the edge toward x is opposite y
    r = inside(:, ix);
    after = neighbors(simplex(r), ix);
    w(r) = cross2(c(r, :), centers(after, :) - q(r, :));
    r = ~r;
    w(r) = cross2(c(r, :), g{ix}(r, :)) + cross2(g{ix}(r, :), half(r, :));
    r = ~inside(:, iy);
    w(r) = w(r) + cross2(g{iy}(r, :), c(r, :)) + cross2(half(r, :), g{iy}(r, :));
    weights(:, a) = w;
  end
end
%=============================================================================
function [weights, vertices] = spaceWeights(points, tri, neighbors, centers, keys, query, owner, simplex)
  % six times the signed volume of each piece, one column per ordered edge (a, b) of the
  % simplex: the part of the Voronoi face of the edge and of the bisector of the query that
  % comes from this simplex. Each row of order is an even permutation (a, b, x, y), so the
  % simplex goes from its facet with x to its facet with y around the edge from a to b.
  order = [1 2 3 4; 1 3 4 2; 1 4 2 3; 2 1 4 3; 2 3 1 4; 2 4 3 1; ...
           3 1 2 4; 3 2 4 1; 3 4 1 2; 4 1 3 2; 4 2 1 3; 4 3 2 1];
  ns = size(tri, 1);
  np = numel(owner);
  vertices = tri(simplex, order(:, 1));
  q = query(owner, :);
  c = centers(simplex, :) - q;
  [p, inside, g] = facetData(points, tri(simplex, :), neighbors(simplex, :), owner, keys, ns, q);
  % for each edge: the nearest point of its Voronoi face plane to the query, and the
  % circumcenter of the query and the edge, where the bisectors of the query meet that plane
  pairs = [1 2; 1 3; 1 4; 2 3; 2 4; 3 4];
  face = cell(1, 6);
  middle = cell(1, 6);
  for k = 1:6
    v = p{pairs(k, 1)};
    w = p{pairs(k, 2)};
    e = w - v;
    face{k} = (sum((v + w) .* e, 2) ./ (2 * sum(e .* e, 2))) .* e;
    middle{k} = triangleCenter(v, w);
  end
  weights = zeros(np, 12);
  for k = 1:12
    a = order(k, 1);
    x = order(k, 3);
    y = order(k, 4);
    edge = find(all(sort(order(k, 1:2)) == pairs, 2));
    f = face{edge};
    m = middle{edge};
    half = p{a} / 2;
    t = zeros(np, 1);
    % the facet that the simplex reaches last around the edge is opposite x, the first one opposite y
    r = inside(:, x);
    after = neighbors(simplex(r), x);
    t(r) = triple(f(r, :), c(r, :), centers(after, :) - q(r, :));
    % a boundary facet adds the edges from c to its center g and from g to m on the face,
    % and from m to g on the bisector: [f, c, g] + [f, g, m] + [half, m, g], or reversed
    r = ~r;
    t(r) = triple(f(r, :), c(r, :) - m(r, :), g{x}(r, :)) + triple(half(r, :), m(r, :), g{x}(r, :));
    r = ~inside(:, y);
    t(r) = t(r) + triple(f(r, :), g{y}(r, :), c(r, :) - m(r, :)) + triple(half(r, :), g{y}(r, :), m(r, :));
    weights(:, k) = t;
  end
end
%=============================================================================
function [p, inside, g] = facetData(points, vertices, neighbors, owner, keys, ns, q)
  % vertices relative to the query, whether the simplex across each facet is in the region
  % of the query, and on the other facets the circumcenter of the query and the facet
  nv = size(vertices, 2);
  p = cell(1, nv);
  for i = 1:nv
    p{i} = points(vertices(:, i), :) - q;
  end
  inside = false(size(vertices));
  g = cell(1, nv);
  for i = 1:nv
    inside(:, i) = inCavity(neighbors(:, i), owner, keys, ns);
    r = ~inside(:, i);
    others = p([1:i - 1, i + 1:nv]);
    for k = 1:numel(others)
      others{k} = others{k}(r, :);
    end
    g{i} = NaN(size(q));
    if nv == 3
      g{i}(r, :) = edgeCenter(others{:});
    else
      g{i}(r, :) = sphereCenter(others{:});
    end
  end
end
%=============================================================================
function [tri, neighbors, centers, radii] = delaunayData(points, tri)
  % simplices with a positive orientation, their neighbors across the facets opposite each
  % vertex (0 on the convex hull), their circumcenters and squared circumradii; a flat simplex
  % of cospherical points takes the orientation of its neighbors and the center of its circle
  [ns, nv] = size(tri);
  nd = nv - 1;
  edges = cell(1, nd);
  for k = 1:nd
    edges{k} = points(tri(:, k + 1), :) - points(tri(:, 1), :);
  end
  lengths = ones(ns, 1);
  for k = 1:nd
    lengths = lengths .* sqrt(sum(edges{k} .^ 2, 2));
  end
  if nd == 2
    volume = cross2(edges{:});
  else
    volume = triple(edges{:});
  end
  flat = abs(volume) <= 1e-13 * lengths;
  orientation = sign(volume);
  orientation(flat) = 0;
  neighbors = simplexNeighbors(tri);
  orientation = orientFlatSimplices(tri, neighbors, orientation);
  swap = orientation < 0;
  tri(swap, [1, 2]) = tri(swap, [2, 1]);
  neighbors(swap, [1, 2]) = neighbors(swap, [2, 1]);
  origin = points(tri(:, 1), :);
  centers = NaN(ns, nd);
  solid = ~flat;
  for k = 1:nd
    edges{k} = points(tri(solid, k + 1), :) - origin(solid, :);
  end
  if nd == 2
    centers(solid, :) = origin(solid, :) + edgeCenter(edges{:});
  else
    centers(solid, :) = origin(solid, :) + sphereCenter(edges{:});
    centers(flat, :) = circleCenters(points, tri(flat, :));
  end
  radii = sum((centers - origin) .^ 2, 2);
end
%=============================================================================
function centers = circleCenters(points, tri)
  % center of the circle of flat tetrahedra, from their facet of largest area
  n = size(tri, 1);
  centers = zeros(n, 3);
  best = -ones(n, 1);
  for k = 1:4
    others = tri(:, [1:k - 1, k + 1:4]);
    a = points(others(:, 2), :) - points(others(:, 1), :);
    b = points(others(:, 3), :) - points(others(:, 1), :);
    area = sum(cross(a, b, 2) .^ 2, 2);
    better = area > best;
    best(better) = area(better);
    centers(better, :) = points(others(better, 1), :) + triangleCenter(a(better, :), b(better, :));
  end
end
%=============================================================================
function neighbors = simplexNeighbors(tri)
  % simplex across the facet opposite each vertex, 0 for a facet of the convex hull
  [ns, nv] = size(tri);
  facets = zeros(ns * nv, nv - 1);
  for k = 1:nv
    facets((k - 1) * ns + (1:ns), :) = tri(:, [1:k - 1, k + 1:nv]);
  end
  [~, ~, group] = unique(sort(facets, 2), 'rows');
  [group, order] = sort(group(:));
  twin = find(group(1:end - 1) == group(2:end));
  first = order(twin);
  second = order(twin + 1);
  neighbors = zeros(ns, nv);
  neighbors(first) = mod(second - 1, ns) + 1;
  neighbors(second) = mod(first - 1, ns) + 1;
end
%=============================================================================
function orientation = orientFlatSimplices(tri, neighbors, orientation)
  % two simplices that share a facet list its vertices in orders of opposite parities, once
  % each is written with its opposite vertex first: a flat simplex takes its orientation from
  % an oriented neighbor, and passes it on to its flat neighbors
  nv = size(tri, 2);
  todo = find(orientation == 0);
  progress = true;
  while ~isempty(todo) && progress
    progress = false;
    for i = 1:nv
      j = neighbors(todo, i);
      known = j > 0;
      known(known) = orientation(j(known)) ~= 0;
      if ~any(known)
        continue
      end
      k = todo(known);
      j = j(known);
      [~, jj] = max(neighbors(j, :) == k, [], 2);
      own = tri(k, [1:i - 1, i + 1:nv]);
      other = tri(j, :).';
      other = reshape(other(bsxfun(@ne, (1:nv).', jj.')), nv - 1, []).';
      orientation(k) = -(-1) .^ (i + jj) .* permutationParity(own, other) .* orientation(j);
      todo = todo(~ismember(todo, k));
      progress = true;
    end
  end
end
%=============================================================================
function p = permutationParity(a, b)
  % parity of the permutation that takes each row of b to the same row of a
  [n, m] = size(a);
  position = zeros(n, m);
  for k = 1:m
    [~, position(:, k)] = max(b == a(:, k), [], 2);
  end
  inversions = zeros(n, 1);
  for k = 1:m - 1
    for l = k + 1:m
      inversions = inversions + (position(:, k) > position(:, l));
    end
  end
  p = 1 - 2 * mod(inversions, 2);
end
%=============================================================================
function keys = cavityKeys(query, simplexId, neighbors, centers, radii)
  % pairs of a query and of a simplex with the query strictly inside its circumsphere, grown
  % from the simplex of the query across the facets, as sorted keys (query - 1) * ns + simplex
  [ns, nv] = size(neighbors);
  keys = ((1:size(query, 1))' - 1) * ns + simplexId(:);
  front = keys;
  while ~isempty(front)
    owner = floor((front - 1) / ns) + 1;
    next = neighbors(front - (owner - 1) * ns, :);
    owner = repmat(owner, nv, 1);
    valid = next(:) > 0;
    candidates = unique((owner(valid) - 1) * ns + next(valid));
    candidates = candidates(~ismember(candidates, keys));
    owner = floor((candidates - 1) / ns) + 1;
    simplex = candidates - (owner - 1) * ns;
    inside = sum((query(owner, :) - centers(simplex, :)) .^ 2, 2) < radii(simplex);
    front = candidates(inside);
    keys = [keys; front];
  end
  keys = sort(keys);
end
%=============================================================================
function in = inCavity(simplex, owner, keys, ns)
  in = simplex > 0;
  in(in) = ismember((owner(in) - 1) * ns + simplex(in), keys);
end
%=============================================================================
function c = cross2(a, b)
  c = a(:, 1) .* b(:, 2) - a(:, 2) .* b(:, 1);
end
%=============================================================================
function t = triple(a, b, c)
  t = sum(a .* cross(b, c, 2), 2);
end
%=============================================================================
function c = edgeCenter(a, b)
  % circumcenter of the origin, a and b in the plane
  d = 2 * cross2(a, b);
  a2 = sum(a .^ 2, 2);
  b2 = sum(b .^ 2, 2);
  c = [b(:, 2) .* a2 - a(:, 2) .* b2, a(:, 1) .* b2 - b(:, 1) .* a2] ./ d;
end
%=============================================================================
function c = sphereCenter(a, b, d)
  % circumcenter of the origin, a, b and d in space
  c = (sum(a .^ 2, 2) .* cross(b, d, 2) + sum(b .^ 2, 2) .* cross(d, a, 2) + ...
       sum(d .^ 2, 2) .* cross(a, b, 2)) ./ (2 * triple(a, b, d));
end
%=============================================================================
function c = triangleCenter(a, b)
  % circumcenter of the origin, a and b in space
  n = cross(a, b, 2);
  c = cross(sum(a .^ 2, 2) .* b - sum(b .^ 2, 2) .* a, n, 2) ./ (2 * sum(n .^ 2, 2));
end
%=============================================================================
