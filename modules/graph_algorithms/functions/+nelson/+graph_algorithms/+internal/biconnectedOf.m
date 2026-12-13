%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [bins, iC] = biconnectedOf(G, varargin)
  % Internal: biconncomp(G, 'OutputForm', form).
  opts = nelson.graph_algorithms.internal.nameValueOptions(varargin, struct('OutputForm', 'vector'));
  form = nelson.graph_algorithms.internal.optionChoice(opts.OutputForm, 'OutputForm', {'vector', 'cell'});
  EN = G.EndNodesData;
  [b, iC, count] = nelson.graph_algorithms.internal.structure('biconncomp', numnodes(G), EN(:, 1), EN(:, 2), false);
  if any(strcmp(G.Nodes.Properties.VariableNames, 'Name'))
    % cut vertices by name
    iC = nelson.graph_algorithms.internal.nodeNamesOf(G, reshape(iC, 1, []));
  end
  if strcmp(form, 'vector')
    bins = b;
    return
  end
  bins = cell(1, count);
  for k = 1:count
    ids = unique(reshape(EN(b == k, :), [], 1));
    ids = reshape(ids, 1, []);
    if any(strcmp(G.Nodes.Properties.VariableNames, 'Name'))
      ids = nelson.graph_algorithms.internal.nodeNamesOf(G, ids);
    end
    bins{k} = ids;
  end
end
%=============================================================================
