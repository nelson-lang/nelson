%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [outside, onHull] = outsideHull(points, tri, query)
  % true for the queries strictly outside the convex hull of the points: across one of
  % its facets from the inner side, by exact orientation tests; onHull is true for the
  % other queries on the plane of a hull facet, which are on the hull
  nq = size(query, 1);
  outside = false(nq, 1);
  onHull = false(nq, 1);
  if nq == 0
    return
  end
  [facets, inner] = hullFacets(points, tri);
  nf = size(facets, 1);
  blockSize = max(1, floor(2 ^ 18 / max(1, nf)));
  for first = 1:blockSize:nq
    rows = (first:min(first + blockSize - 1, nq))';
    side = facetSides(points, facets, query(rows, :));
    across = side ~= 0 & side ~= inner.';
    outside(rows) = any(across, 2);
    onHull(rows) = any(side == 0, 2);
  end
  onHull = onHull & ~outside;
end
%=============================================================================
function side = facetSides(points, facets, query)
  % orientation sign of each query (row) against each facet (column); the 2-D and 3-D
  % floating-point determinants are computed for all pairs at once, as orientationSign
  % does for one pair, and the pairs too close to call get its exact test
  [m, nd] = size(query);
  nf = size(facets, 1);
  if nd ~= 2 && nd ~= 3
    side = reshape(orientationSign(points, facets(repelem((1:nf)', m), :), repmat(query, nf, 1)), m, nf);
    return
  end
  delta = cell(nd, nd);
  for j = 1:nd
    for k = 1:nd
      delta{j, k} = points(facets(:, j), k).' - query(:, k);
    end
  end
  if nd == 2
    t1 = delta{1, 1} .* delta{2, 2};
    t2 = delta{1, 2} .* delta{2, 1};
    d = t1 - t2;
    bound = 8 * eps * (abs(t1) + abs(t2));
  else
    m1 = delta{2, 2} .* delta{3, 3};
    m2 = delta{2, 3} .* delta{3, 2};
    m3 = delta{2, 3} .* delta{3, 1};
    m4 = delta{2, 1} .* delta{3, 3};
    m5 = delta{2, 1} .* delta{3, 2};
    m6 = delta{2, 2} .* delta{3, 1};
    d = delta{1, 1} .* (m1 - m2) + delta{1, 2} .* (m3 - m4) + delta{1, 3} .* (m5 - m6);
    bound = 16 * eps * (abs(delta{1, 1}) .* (abs(m1) + abs(m2)) + abs(delta{1, 2}) .* (abs(m3) + abs(m4)) + ...
      abs(delta{1, 3}) .* (abs(m5) + abs(m6)));
  end
  side = sign(d);
  [row, column] = find(~(abs(d) > bound));
  if ~isempty(row)
    side(row + (column - 1) * m) = orientationSign(points, facets(column, :), query(row, :));
  end
end
%=============================================================================
