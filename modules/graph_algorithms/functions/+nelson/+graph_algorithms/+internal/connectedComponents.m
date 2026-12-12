%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [bins, binsizes] = connectedComponents(G, directed, varargin)
  % Internal: conncomp(G, 'Type', type, 'OutputForm', form).
  opts = nelson.graph_algorithms.internal.nameValueOptions(varargin, struct('Type', 'strong', 'OutputForm', 'vector'));
  kind = nelson.graph_algorithms.internal.optionChoice(opts.Type, 'Type', {'strong', 'weak'});
  form = nelson.graph_algorithms.internal.optionChoice(opts.OutputForm, 'OutputForm', {'vector', 'cell'});
  EN = G.EndNodesData;
  N = numnodes(G);
  [b, count] = nelson.graph_algorithms.internal.components(kind, N, EN(:, 1), EN(:, 2), directed);
  b = reshape(b, 1, []);
  binsizes = reshape(accumarray(b(:), 1, [count, 1]), 1, []);
  if strcmp(form, 'vector')
    bins = b;
    return
  end
  bins = cell(1, count);
  hasNames = any(strcmp(G.Nodes.Properties.VariableNames, 'Name'));
  for k = 1:count
    ids = find(b == k);
    if hasNames
      ids = nelson.graph_algorithms.internal.nodeNamesOf(G, ids);
    end
    bins{k} = ids;
  end
end
%=============================================================================
