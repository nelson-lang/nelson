%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [P, edgeperm] = isomorphismOf(G1, G2, directed, varargin)
  % Internal: isomorphism(G1, G2, 'NodeVariables', vars, 'EdgeVariables', vars).
  if ~strcmp(class(G1), class(G2))
    error('Nelson:graph_algorithms:graphTypeMismatch', _('Both graphs must be of the same type.'));
  end
  opts = nelson.graph_algorithms.internal.nameValueOptions(varargin, struct('NodeVariables', {{}}, 'EdgeVariables', {{}}));
  N1 = numnodes(G1);
  N2 = numnodes(G2);
  E1 = G1.EndNodesData;
  E2 = G2.EndNodesData;
  [n1, n2] = labels(G1, G2, 'Nodes', opts.NodeVariables, N1, N2);
  [e1, e2] = labels(G1, G2, 'Edges', opts.EdgeVariables, size(E1, 1), size(E2, 1));
  if N1 == 0 && N2 == 0
    P = zeros(0, 1);
    edgeperm = zeros(0, 1);
    return
  end
  [P, edgeperm] = nelson.graph_algorithms.internal.structure('isomorphism', N1, E1(:, 1), E1(:, 2), directed, N2, E2(:, 1), E2(:, 2), n1, n2, e1, e2);
  if isempty(P)
    P = [];
    edgeperm = [];
    return
  end
  % edgeperm(k): index, in reordernodes(G2, P), of the edge matched with edge k of G1
  if nargout > 1
    [~, order] = reordernodes(G2, P);
    position = zeros(numel(order), 1);
    position(order) = 1:numel(order);
    edgeperm = position(edgeperm);
  end
end
%=============================================================================
function [c1, c2] = labels(G1, G2, tableName, vars, n1, n2)
  % integer codes, common to both graphs, of the rows of the variables vars of their Nodes or
  % Edges tables (built only when variables are given)
  c1 = [];
  c2 = [];
  if isempty(vars)
    return
  end
  T1 = G1.(tableName);
  T2 = G2.(tableName);
  vars = cellstr(vars);
  codes = zeros(n1 + n2, numel(vars));
  for k = 1:numel(vars)
    name = vars{k};
    if ~any(strcmp(T1.Properties.VariableNames, name)) || ~any(strcmp(T2.Properties.VariableNames, name))
      error('Nelson:graph_algorithms:unknownVariable', _('Variable ''%s'' must exist in both graphs.'), name);
    end
    a = T1.(name);
    b = T2.(name);
    if iscategorical(a) || isstring(a) || iscellstr(a)
      values = [cellstr(string(a(:))); cellstr(string(b(:)))];
    else
      if size(a, 2) ~= size(b, 2)
        error('Nelson:graph_algorithms:variableSizeMismatch', _('Variable ''%s'' must have the same number of columns in both graphs.'), name);
      end
      values = [double(a); double(b)];
    end
    if iscell(values)
      [~, ~, codes(:, k)] = unique(values);
    else
      [~, ~, codes(:, k)] = unique(values, 'rows');
    end
  end
  [~, ~, combined] = unique(codes, 'rows');
  c1 = combined(1:n1);
  c2 = combined(n1 + 1:end);
end
%=============================================================================
