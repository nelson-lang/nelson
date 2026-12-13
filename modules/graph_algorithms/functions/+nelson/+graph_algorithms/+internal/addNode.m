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
  hasNames = istable(NodeData) && any(strcmp(NodeData.Properties.VariableNames, 'Name'));
  if istable(value)
    newRows = value;
    k = height(newRows);
    if hasNames && ~any(strcmp(newRows.Properties.VariableNames, 'Name'))
      error('Nelson:graph_algorithms:noNodeNames', _('New nodes must have names when the graph nodes have names.'));
    end
  elseif isnumeric(value)
    if ~isscalar(value) || ~isreal(value) || value < 0 || value ~= fix(value) || ~isfinite(value)
      error('Nelson:graph_algorithms:invalidNumNodes', _('Number of nodes must be a nonnegative integer scalar.'));
    end
    k = double(value);
    newRows = [];
    if hasNames && k > 0
      % new nodes are named Node<index>
      names = defaultNames(N + 1, N + k);
      if any(ismember(names, NodeData.Name))
        error('Nelson:graph_algorithms:defaultNameExists', ...
          _('A default name of the new nodes is already a node name: give the new nodes unique names.'));
      end
      newRows = table(names, 'VariableNames', {'Name'});
    end
  else
    names = nelson.graph_algorithms.internal.checkNames(value);
    if ~hasNames
      % existing nodes are named Node1, ..., NodeN
      if width(NodeData) == 0
        NodeData = table(defaultNames(1, N), 'VariableNames', {'Name'});
      else
        NodeData.Name = defaultNames(1, N);
      end
      hasNames = true;
    end
    k = numel(names);
    newRows = table(names, 'VariableNames', {'Name'});
  end
  vars = NodeData.Properties.VariableNames;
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
        cols{j} = repmat({[]}, k, size(v, 2));
      elseif isstring(v)
        cols{j} = repmat(string(missing), k, size(v, 2));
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
  if hasNames
    NodeData.Name = nelson.graph_algorithms.internal.checkNames(NodeData.Name);
  end
end
%=============================================================================
function names = defaultNames(first, last)
  names = cell(max(last - first + 1, 0), 1);
  for k = first:last
    names{k - first + 1} = sprintf('Node%d', k);
  end
end
%=============================================================================
