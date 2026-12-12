%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [NodeData, N] = addNode(NodeData, N, value)
  % Internal: addnode(G, nbNodes), addnode(G, names), addnode(G, NodeTable)
  hasNames = ~isempty(NodeData) && any(strcmp(NodeData.Properties.VariableNames, 'Name'));
  vars = NodeData.Properties.VariableNames;
  if istable(value)
    newRows = value;
    k = height(newRows);
    if hasNames && ~any(strcmp(newRows.Properties.VariableNames, 'Name'))
      error('Nelson:graph_algorithms:noNodeNames', _('New nodes must have names when the graph nodes have names.'));
    end
  elseif isnumeric(value)
    if ~isscalar(value) || value < 0 || value ~= fix(value)
      error('Nelson:graph_algorithms:invalidNumNodes', _('Number of nodes must be a nonnegative integer scalar.'));
    end
    if hasNames && value > 0
      error('Nelson:graph_algorithms:noNodeNames', _('New nodes must have names when the graph nodes have names.'));
    end
    k = double(value);
    newRows = [];
  else
    names = nelson.graph_algorithms.internal.checkNames(value);
    if ~hasNames && N > 0
      error('Nelson:graph_algorithms:noNodeNames', _('Node names cannot be added: the graph nodes have no names.'));
    end
    k = numel(names);
    newRows = table(names, 'VariableNames', {'Name'});
  end
  if isempty(vars)
    if isempty(newRows)
      NodeData = nelson.graph_algorithms.internal.emptyTable(N + k);
    elseif N == 0
      NodeData = newRows;
    else
      error('Nelson:graph_algorithms:unknownNodeVariable', _('The new nodes must have the same variables as the graph nodes.'));
    end
  else
    cols = cell(1, numel(vars));
    for j = 1:numel(vars)
      v = NodeData.(vars{j});
      if iscell(v)
        cols{j} = repmat({''}, k, size(v, 2));
      elseif isstring(v)
        cols{j} = repmat("", k, size(v, 2));
      elseif islogical(v)
        cols{j} = false(k, size(v, 2));
      elseif isnumeric(v)
        cols{j} = zeros(k, size(v, 2), class(v));
      else
        cols{j} = repmat(v(1, :), k, 1);
      end
    end
    if ~isempty(newRows)
      gnames = newRows.Properties.VariableNames;
      for j = 1:numel(gnames)
        pos = find(strcmp(vars, gnames{j}));
        if isempty(pos)
          error('Nelson:graph_algorithms:unknownNodeVariable', _('The new nodes must have the same variables as the graph nodes.'));
        end
        cols{pos} = newRows.(gnames{j});
      end
    end
    filled = table(cols{:}, 'VariableNames', vars);
    NodeData = [NodeData; filled];
  end
  N = N + k;
  if any(strcmp(NodeData.Properties.VariableNames, 'Name'))
    NodeData.Name = nelson.graph_algorithms.internal.checkNames(NodeData.Name);
  end
end
%=============================================================================
