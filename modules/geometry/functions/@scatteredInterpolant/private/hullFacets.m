%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [facets, inner] = hullFacets(points, tri)
  % facets that belong to a single simplex, with the orientation sign of the vertex opposite to each
  [ns, nv] = size(tri);
  facets = zeros(ns * nv, nv - 1);
  opposite = zeros(ns * nv, 1);
  for k = 1:nv
    rows = (k - 1) * ns + (1:ns);
    facets(rows, :) = tri(:, [1:k - 1, k + 1:nv]);
    opposite(rows) = tri(:, k);
  end
  [~, ~, group] = unique(sort(facets, 2), 'rows');
  counts = accumarray(group(:), 1);
  boundary = counts(group(:)) == 1;
  facets = facets(boundary, :);
  inner = orientationSign(points, facets, points(opposite(boundary), :));
  facets = facets(inner ~= 0, :);
  inner = inner(inner ~= 0);
end
%=============================================================================
