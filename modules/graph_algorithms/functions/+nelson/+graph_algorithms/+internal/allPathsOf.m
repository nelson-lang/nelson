%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [paths, edgepaths] = allPathsOf(G, directed, s, t, varargin)
  % Internal: allpaths(G, s, t, 'MaxNumPaths', n, 'MaxPathLength', l, 'MinPathLength', m).
  opts = nelson.graph_algorithms.internal.nameValueOptions(varargin, struct('MaxNumPaths', Inf, 'MaxPathLength', Inf, 'MinPathLength', 0));
  limits = checkLimits(opts.MaxNumPaths, opts.MaxPathLength, opts.MinPathLength);
  [src, byNameS] = nelson.graph_algorithms.internal.resolveNodes(G, s, false);
  [dst, byNameT] = nelson.graph_algorithms.internal.resolveNodes(G, t, false);
  if numel(src) ~= 1 || numel(dst) ~= 1
    error('Nelson:graph_algorithms:invalidNodeID', _('A single node identifier is expected.'));
  end
  EN = G.EndNodesData;
  [paths, edgepaths] = nelson.graph_algorithms.internal.structure('allpaths', numnodes(G), EN(:, 1), EN(:, 2), directed, src, dst, limits{:});
  if byNameS || byNameT
    paths = nelson.graph_algorithms.internal.namedRows(G, paths, isstring(s) || isstring(t));
  end
end
%=============================================================================
function limits = checkLimits(maxCount, maxLength, minLength)
  values = {maxCount, maxLength, minLength};
  names = {'MaxNumPaths', 'MaxPathLength', 'MinPathLength'};
  for k = 1:3
    v = values{k};
    if ~(isnumeric(v) && isreal(v) && isscalar(v)) || v < 0 || (isfinite(v) && v ~= fix(v)) || isnan(v)
      error('Nelson:graph_algorithms:invalidLimit', _('''%s'' must be a nonnegative integer scalar or Inf.'), names{k});
    end
    values{k} = double(v);
  end
  limits = values;
end
%=============================================================================
