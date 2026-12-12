%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [H, eind, ecount] = simplify(G, directed, varargin)
  % Internal: simplify(G), simplify(G, pickmethod), simplify(G, aggregationmethod), 'keepselfloops'.
  method = 'first';
  keepSelfLoops = false;
  for k = 1:numel(varargin)
    opt = lower(char(varargin{k}));
    switch opt
      case {'first', 'last', 'min', 'max', 'sum', 'mean'}
        method = opt;
      case 'keepselfloops'
        keepSelfLoops = true;
      case 'omitselfloops'
        keepSelfLoops = false;
      otherwise
        error('Nelson:graph_algorithms:invalidOption', _('Invalid simplify option.'));
    end
  end
  hasWeight = any(strcmp(G.EdgeData.Properties.VariableNames, 'Weight'));
  if any(strcmp(method, {'min', 'max', 'sum', 'mean'})) && ~hasWeight
    error('Nelson:graph_algorithms:noWeights', _('This method requires a Weight variable.'));
  end
  S = G.EndNodesData(:, 1);
  T = G.EndNodesData(:, 2);
  M = numel(S);
  % edges are sorted, so parallel edges are consecutive
  if M == 0
    groupId = zeros(0, 1);
  else
    newGroup = [true; (S(2:end) ~= S(1:end-1)) | (T(2:end) ~= T(1:end-1))];
    groupId = cumsum(newGroup);
  end
  nbGroups = max([groupId; 0]);
  ecountAll = accumarray(groupId, 1, [nbGroups, 1]);
  pick = zeros(nbGroups, 1);
  for g = 1:nbGroups
    members = find(groupId == g);
    switch method
      case 'last'
        pick(g) = members(end);
      case 'min'
        [~, k] = min(G.EdgeData.Weight(members));
        pick(g) = members(k);
      case 'max'
        [~, k] = max(G.EdgeData.Weight(members));
        pick(g) = members(k);
      otherwise
        pick(g) = members(1);
    end
  end
  data = G.EdgeData(pick, :);
  if strcmp(method, 'sum')
    data.Weight = accumarray(groupId, G.EdgeData.Weight, [nbGroups, 1]);
  elseif strcmp(method, 'mean')
    data.Weight = accumarray(groupId, G.EdgeData.Weight, [nbGroups, 1]) ./ ecountAll;
  end
  keepGroup = true(nbGroups, 1);
  if ~keepSelfLoops
    keepGroup = S(pick) ~= T(pick);
  end
  H = G;
  H.EndNodesData = [S(pick(keepGroup)), T(pick(keepGroup))];
  H.EdgeData = data(keepGroup, :);
  groupMap = zeros(nbGroups, 1);
  groupMap(keepGroup) = 1:sum(keepGroup);
  eind = zeros(M, 1);
  if M > 0
    eind = groupMap(groupId);
  end
  ecount = ecountAll(keepGroup);
end
%=============================================================================
