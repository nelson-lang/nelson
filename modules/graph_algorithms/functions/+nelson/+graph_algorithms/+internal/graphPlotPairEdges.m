%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function idx = graphPlotPairEdges(endNodes, s, t, directed)
  % Indices (column) of every edge between s and t (both directions for an undirected graph).
  if directed
    idx = find(endNodes(:, 1) == s & endNodes(:, 2) == t);
  else
    idx = find((endNodes(:, 1) == s & endNodes(:, 2) == t) | (endNodes(:, 1) == t & endNodes(:, 2) == s));
  end
end
%=============================================================================
