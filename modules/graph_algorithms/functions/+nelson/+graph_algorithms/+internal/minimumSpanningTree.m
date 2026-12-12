%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [T, pred] = minimumSpanningTree(G, varargin)
  % Internal: minspantree(G, 'Method', m, 'Root', r, 'Type', type).
  opts = nelson.graph_algorithms.internal.nameValueOptions(varargin, struct('Method', 'dense', 'Root', 1, 'Type', 'tree'));
  method = nelson.graph_algorithms.internal.optionChoice(opts.Method, 'Method', {'dense', 'sparse'});
  kind = nelson.graph_algorithms.internal.optionChoice(opts.Type, 'Type', {'tree', 'forest'});
  N = numnodes(G);
  pred = zeros(1, 0);
  if N == 0
    T = G;
    return
  end
  root = nelson.graph_algorithms.internal.resolveNodes(G, opts.Root, false);
  if numel(root) ~= 1
    error('Nelson:graph_algorithms:invalidNodeID', _('A single node identifier is expected.'));
  end
  [weights, ~] = nelson.graph_algorithms.internal.plotData(G);
  EN = G.EndNodesData;
  [keep, pred] = nelson.graph_algorithms.internal.minspantree(N, EN(:, 1), EN(:, 2), weights, root, strcmp(method, 'dense'), strcmp(kind, 'forest'));
  drop = setdiff((1:size(EN, 1))', keep);
  T = rmedge(G, drop);
end
%=============================================================================
