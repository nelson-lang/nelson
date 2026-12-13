%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [mf, GF, cs, ct] = maxFlow(G, directed, s, t, varargin)
  % Internal: maxflow(G, s, t[, algorithm]).
  algorithm = 'searchtrees';
  if ~isempty(varargin)
    if ~directed
      error('Nelson:graph_algorithms:maxflowAlgorithmDirected', _('The algorithm can be chosen only for a directed graph.'));
    end
    if numel(varargin) > 1
      error('Nelson:graph_algorithms:tooManyInputs', _('Too many input arguments.'));
    end
    algorithm = nelson.graph_algorithms.internal.optionChoice(varargin{1}, 'algorithm', {'searchtrees', 'augmentpath', 'pushrelabel'});
  end
  [src, byNameS] = nelson.graph_algorithms.internal.resolveNodes(G, s, false);
  [dst, byNameT] = nelson.graph_algorithms.internal.resolveNodes(G, t, false);
  if numel(src) ~= 1 || numel(dst) ~= 1
    error('Nelson:graph_algorithms:invalidNodeID', _('A single node identifier is expected.'));
  end
  if src == dst
    error('Nelson:graph_algorithms:sameSourceSink', _('Source and target nodes must be different.'));
  end
  EN = G.EndNodesData;
  N = numnodes(G);
  [capacity, ~] = nelson.graph_algorithms.internal.plotData(G);
  if isempty(capacity)
    capacity = ones(size(EN, 1), 1);
  elseif any(capacity < 0)
    error('Nelson:graph_algorithms:negativeCapacity', _('Edge capacities must be nonnegative.'));
  end
  if directed && ~strcmp(algorithm, 'searchtrees') && hasAntiparallel(EN(capacity ~= 0, :))
    error('Nelson:graph_algorithms:antiparallelEdges', _('This algorithm does not support a graph with edges in both directions between two nodes.'));
  end
  [mf, f, side] = nelson.graph_algorithms.internal.flow('max', N, EN(:, 1), EN(:, 2), directed, capacity, src, dst);
  if nargout < 2
    return
  end
  % flow graph: one edge per pair of nodes with a nonzero net flow
  f = reshape(f, [], 1);
  S = EN(:, 1);
  T = EN(:, 2);
  back = f < 0;
  [S(back), T(back)] = deal(T(back), S(back));
  f = abs(f);
  keep = f ~= 0;
  S = S(keep);
  T = T(keep);
  f = f(keep);
  if isempty(S)
    pairs = zeros(0, 2);
    w = zeros(0, 1);
  else
    [pairs, ~, k] = unique([S, T], 'rows');
    w = accumarray(k, f);
    if ~directed
      % opposite flows between two nodes cancel
      key = sort(pairs, 2);
      sgn = 1 - 2 * (pairs(:, 1) > pairs(:, 2));
      [ukey, ~, kk] = unique(key, 'rows');
      net = accumarray(kk, sgn .* w);
      pairs = ukey;
      pairs(net < 0, :) = pairs(net < 0, [2 1]);
      w = abs(net);
      pairs = pairs(w ~= 0, :);
      w = w(w ~= 0);
    end
  end
  nodes = G.Nodes;
  if isempty(nodes.Properties.VariableNames)
    nodes = N;
  end
  % the Weight variable holds the flows, even when there is none
  GF = digraph(pairs(:, 1), pairs(:, 2), table(double(w(:)), 'VariableNames', {'Weight'}), nodes);
  side = logical(reshape(side, [], 1));
  cs = find(side);
  ct = find(~side);
  if byNameS && byNameT
    asString = isstring(s) || isstring(t);
    cs = nelson.graph_algorithms.internal.nodeNamesOf(G, cs, asString);
    ct = nelson.graph_algorithms.internal.nodeNamesOf(G, ct, asString);
  end
end
%=============================================================================
function tf = hasAntiparallel(EN)
  tf = false;
  if isempty(EN)
    return
  end
  forward = EN(EN(:, 1) ~= EN(:, 2), :);
  tf = any(ismember(forward(:, [2 1]), forward, 'rows'));
end
%=============================================================================
