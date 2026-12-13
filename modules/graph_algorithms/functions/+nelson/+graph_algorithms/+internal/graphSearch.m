%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [T, E] = graphSearch(G, directed, depthFirst, s, withEdgeIndices, varargin)
  % Internal: bfsearch and dfsearch; edge indices are given for a single edge event only.
  eventNames = {'startnode', 'discovernode', 'finishnode', 'edgetonew', 'edgetodiscovered', 'edgetofinished'};
  [src, byName] = nelson.graph_algorithms.internal.resolveNodes(G, s, false);
  if numel(src) ~= 1
    error('Nelson:graph_algorithms:invalidNodeID', _('A single node identifier is expected.'));
  end
  args = varargin;
  events = 'discovernode';
  if ~isempty(args) && ~(mod(numel(args), 2) == 0 && nelson.graph_algorithms.internal.isOptionName(args{1}, {'Restart'}))
    events = args{1};
    args(1) = [];
  end
  opts = nelson.graph_algorithms.internal.nameValueOptions(args, struct('Restart', false));
  restart = opts.Restart;
  if ~(islogical(restart) || isnumeric(restart)) || ~isscalar(restart)
    error('Nelson:graph_algorithms:invalidOptionValue', _('Invalid value for option %s.'), 'Restart');
  end
  if isstring(events)
    events = cellstr(events);
  elseif ischar(events)
    events = {events};
  end
  if ~iscellstr(events) || isempty(events)
    error('Nelson:graph_algorithms:invalidEvents', _('Events must be event names.'));
  end
  codes = [];
  asTable = false;
  for k = 1:numel(events)
    if strcmpi(events{k}, 'allevents')
      codes = [codes, 0:5];
      asTable = true;
    else
      c = find(strcmpi(eventNames, events{k}));
      if isempty(c)
        error('Nelson:graph_algorithms:invalidEvents', _('Unknown search event: %s.'), events{k});
      end
      codes = [codes, c - 1];
    end
  end
  % a single event gives a vector, several events or allevents give a table
  asTable = asTable || numel(events) > 1;
  codes = unique(codes);
  if withEdgeIndices && (asTable || codes < 3)
    error('Nelson:graph_algorithms:edgeIndicesNeedEdgeEvent', ...
      _('Edge indices are returned only for a single edgetonew, edgetodiscovered or edgetofinished event.'));
  end
  mask = sum(2 .^ codes);
  EN = G.EndNodesData;
  [ev, nd, fr, to, ed] = nelson.graph_algorithms.internal.search(numnodes(G), EN(:, 1), EN(:, 2), directed, src, depthFirst, mask, logical(restart));
  if ~asTable
    if codes <= 2
      T = nd;
      if byName
        T = nelson.graph_algorithms.internal.nodeNamesOf(G, nd, isstring(s));
      end
      E = zeros(0, 1);
    else
      T = [fr, to];
      if byName
        T = nelson.graph_algorithms.internal.nodeNamesOf(G, T, isstring(s));
      end
      E = ed;
    end
    return
  end
  Event = categorical(ev, 0:5, eventNames);
  Node = nd;
  Edge = [fr, to];
  if byName
    % events without node or edge hold []
    Node = cell(size(nd));
    Edge = cell(size(Edge));
    hasNode = ~isnan(nd);
    Node(hasNode) = nelson.graph_algorithms.internal.nodeNamesOf(G, nd(hasNode));
    hasEdge = ~isnan(fr);
    Edge(hasEdge, :) = nelson.graph_algorithms.internal.nodeNamesOf(G, [fr(hasEdge), to(hasEdge)]);
  end
  EdgeIndex = ed;
  T = table(Event, Node, Edge, EdgeIndex);
  E = ed;
end
%=============================================================================
