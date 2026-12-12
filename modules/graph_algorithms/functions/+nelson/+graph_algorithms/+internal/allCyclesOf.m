%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [cycles, edgecycles] = allCyclesOf(G, directed, varargin)
  % Internal: allcycles(G, 'MaxNumCycles', n, 'MaxCycleLength', l, 'MinCycleLength', m).
  opts = nelson.graph_algorithms.internal.nameValueOptions(varargin, struct('MaxNumCycles', Inf, 'MaxCycleLength', Inf, 'MinCycleLength', 1));
  values = {opts.MaxNumCycles, opts.MaxCycleLength, opts.MinCycleLength};
  names = {'MaxNumCycles', 'MaxCycleLength', 'MinCycleLength'};
  for k = 1:3
    v = values{k};
    if ~(isnumeric(v) && isreal(v) && isscalar(v)) || v < 0 || (isfinite(v) && v ~= fix(v)) || isnan(v)
      error('Nelson:graph_algorithms:invalidLimit', _('''%s'' must be a nonnegative integer scalar or Inf.'), names{k});
    end
    values{k} = double(v);
  end
  EN = G.EndNodesData;
  [cycles, edgecycles] = nelson.graph_algorithms.internal.structure('allcycles', numnodes(G), EN(:, 1), EN(:, 2), directed, values{:});
  cycles = nelson.graph_algorithms.internal.namedRows(G, cycles, false);
end
%=============================================================================
