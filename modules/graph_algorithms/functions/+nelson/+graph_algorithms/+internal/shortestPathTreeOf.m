%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [TR, D, E] = shortestPathTreeOf(G, directed, s, varargin)
  % Internal: shortestpathtree(G, s, t, 'OutputForm', form, 'Method', m).
  optionNames = {'OutputForm', 'Method'};
  args = varargin;
  t = 'all';
  if ~isempty(args) && ~nelson.graph_algorithms.internal.isOptionName(args{1}, optionNames)
    t = args{1};
    args(1) = [];
  end
  opts = nelson.graph_algorithms.internal.nameValueOptions(args, struct('OutputForm', 'tree', 'Method', 'auto'));
  form = nelson.graph_algorithms.internal.optionChoice(opts.OutputForm, 'OutputForm', {'tree', 'cell', 'vector'});
  [weights, method] = nelson.graph_algorithms.internal.pathMethod(G, directed, opts.Method, {'unweighted', 'positive', 'mixed', 'acyclic'});
  [src, byNameS] = nelson.graph_algorithms.internal.resolveNodes(G, s, true);
  [dst, byNameT] = nelson.graph_algorithms.internal.resolveNodes(G, t, true);
  N = numnodes(G);
  if numel(src) == 1
    root = src;
    others = dst;
    reverse = false;
  elseif numel(dst) == 1
    root = dst;
    others = src;
    reverse = true;
  else
    error('Nelson:graph_algorithms:invalidNodeID', _('Either the source or the target must be a single node.'));
  end
  [Dall, Pr, Er] = nelson.graph_algorithms.internal.shortestTree(G, directed, weights, method, root, reverse);
  D = reshape(Dall(others), 1, []);
  % nodes on the paths between root and the other nodes, climbed one level at a time
  onTree = false(1, N);
  onTree(root) = true;
  current = reshape(others(~isinf(Dall(others))), 1, []);
  while ~isempty(current)
    current = unique(current(~onTree(current)));
    onTree(current) = true;
    current = Pr(current);
  end
  members = find(onTree);
  members(members == root) = [];
  byName = (byNameS || byNameT) && any(strcmp(G.Nodes.Properties.VariableNames, 'Name'));
  switch form
    case 'tree'
      if reverse
        TR = nelson.graph_algorithms.internal.digraphFromPairs(G, members, Pr(members), Er(members));
      else
        TR = nelson.graph_algorithms.internal.digraphFromPairs(G, Pr(members), members, Er(members));
      end
      E = false(size(G.EndNodesData, 1), 1);
      E(Er(members)) = true;
    case 'cell'
      TR = cell(numel(others), 1);
      E = cell(numel(others), 1);
      for k = 1:numel(others)
        v = others(k);
        if isinf(Dall(v))
          TR{k} = [];
          E{k} = [];
          continue
        end
        path = v;
        edges = zeros(1, 0);
        while v ~= root
          edges = [Er(v), edges];
          v = Pr(v);
          path = [v, path];
        end
        if reverse
          path = fliplr(path);
          edges = fliplr(edges);
        end
        if byName
          path = nelson.graph_algorithms.internal.nodeNamesOf(G, path);
        end
        TR{k} = path;
        E{k} = edges;
      end
    otherwise
      TR = NaN(1, N);
      E = NaN(1, N);
      TR(root) = 0;
      E(root) = 0;
      TR(members) = Pr(members);
      E(members) = Er(members);
  end
end
%=============================================================================
