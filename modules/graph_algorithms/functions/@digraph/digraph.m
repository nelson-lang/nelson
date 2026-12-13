%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef digraph
  % digraph Graph with directed edges.
  properties (Dependent)
    Edges
    Nodes
  end
  properties (Hidden)
    EndNodesData = zeros(0, 2)
    EdgeData = []
    NodeData = []
    NodeCount = 0
  end
  methods
    %-------------------------------------------------------------------------
    function G = digraph(varargin)
      if nargin == 1 && isa(varargin{1}, 'digraph')
        G = varargin{1};
        return
      end
      [S, T, EdgeData, NodeData, N] = nelson.graph_algorithms.internal.construct(true, varargin{:});
      G.EndNodesData = [S, T];
      G.EdgeData = EdgeData;
      G.NodeData = NodeData;
      G.NodeCount = N;
    end
    %-------------------------------------------------------------------------
    function value = get.Edges(G)
      value = nelson.graph_algorithms.internal.edgesTable(G.EndNodesData, G.EdgeData, G.NodeData);
    end
    %-------------------------------------------------------------------------
    function G = set.Edges(G, value)
      G.EdgeData = nelson.graph_algorithms.internal.setEdges(value, G.EndNodesData, G.NodeData);
    end
    %-------------------------------------------------------------------------
    function value = get.Nodes(G)
      value = G.NodeData;
    end
    %-------------------------------------------------------------------------
    function G = set.Nodes(G, value)
      G.NodeData = nelson.graph_algorithms.internal.setNodes(value, G.NodeCount);
    end
    %-------------------------------------------------------------------------
    function n = numnodes(G)
      n = G.NodeCount;
    end
    %-------------------------------------------------------------------------
    function n = numedges(G)
      n = size(G.EndNodesData, 1);
    end
    %-------------------------------------------------------------------------
    function disp(G)
      nelson.graph_algorithms.internal.displayGraph(G, 'digraph');
    end
    %-------------------------------------------------------------------------
    function display(G, name)
      if nargin < 2
        name = inputname(1);
      end
      if ~isempty(name)
        fprintf('%s =\n\n', name);
      end
      nelson.graph_algorithms.internal.displayGraph(G, 'digraph');
    end
    %-------------------------------------------------------------------------
    function ids = findnode(G, nodeIDs)
      ids = nelson.graph_algorithms.internal.findNode(G.NodeData, G.NodeCount, nodeIDs);
    end
    %-------------------------------------------------------------------------
    function varargout = findedge(G, varargin)
      [varargout{1:max(nargout, 1)}] = nelson.graph_algorithms.internal.findEdge(G.EndNodesData, G.NodeData, ...
        G.NodeCount, true, nargout, false, varargin{:});
    end
    %-------------------------------------------------------------------------
    function c = edgecount(G, s, t)
      [idx, pairs] = nelson.graph_algorithms.internal.findEdge(G.EndNodesData, G.NodeData, G.NodeCount, true, 2, ...
        true, s, t);
      sId = findnode(G, s);
      tId = findnode(G, t);
      nbPairs = max(numel(sId), numel(tId));
      c = accumarray(pairs(:), 1, [nbPairs, 1]);
      if isempty(idx)
        c = zeros(nbPairs, 1);
      end
    end
    %-------------------------------------------------------------------------
    function tf = ismultigraph(G)
      tf = nelson.graph_algorithms.internal.query('ismultigraph', G.NodeCount, G.EndNodesData, [], true);
    end
    %-------------------------------------------------------------------------
    function G = addedge(G, varargin)
      [G.EndNodesData, G.EdgeData, G.NodeData, G.NodeCount] = nelson.graph_algorithms.internal.addEdge(G.EndNodesData, G.EdgeData, G.NodeData, G.NodeCount, true, varargin{:});
    end
    %-------------------------------------------------------------------------
    function G = rmedge(G, varargin)
      [G.EndNodesData, G.EdgeData] = nelson.graph_algorithms.internal.rmEdge(G.EndNodesData, G.EdgeData, G.NodeData, G.NodeCount, true, varargin{:});
    end
    %-------------------------------------------------------------------------
    function G = addnode(G, value)
      [G.NodeData, G.NodeCount] = nelson.graph_algorithms.internal.addNode(G.NodeData, G.NodeCount, value);
    end
    %-------------------------------------------------------------------------
    function G = rmnode(G, nodeIDs)
      [G.EndNodesData, G.EdgeData, G.NodeData, G.NodeCount] = nelson.graph_algorithms.internal.rmNode(G.EndNodesData, G.EdgeData, G.NodeData, G.NodeCount, nodeIDs);
    end
    %-------------------------------------------------------------------------
    function [H, idx] = reordernodes(G, order)
      [H, idx] = nelson.graph_algorithms.internal.reorderNodes(G, order, true);
    end
    %-------------------------------------------------------------------------
    function H = subgraph(G, nodeIDs)
      H = nelson.graph_algorithms.internal.subgraph(G, nodeIDs, true);
    end
    %-------------------------------------------------------------------------
    function varargout = simplify(G, varargin)
      [varargout{1:max(nargout, 1)}] = nelson.graph_algorithms.internal.simplify(G, true, varargin{:});
    end
    %-------------------------------------------------------------------------
    function A = adjacency(G, varargin)
      A = nelson.graph_algorithms.internal.adjacency(G.EndNodesData, G.EdgeData, G.NodeCount, true, varargin{:});
    end
    %-------------------------------------------------------------------------
    function I = incidence(G)
      I = nelson.graph_algorithms.internal.incidence(G.EndNodesData, G.NodeCount);
    end
    %-------------------------------------------------------------------------
    function [eid, nid] = outedges(G, nodeID)
      [eid, nid] = nelson.graph_algorithms.internal.incidentEdges(G, nodeID, 'out', true);
    end
    %-------------------------------------------------------------------------
    function d = indegree(G, nodeIDs)
      [~, d] = nelson.graph_algorithms.internal.query('degree', G.NodeCount, G.EndNodesData, [], true);
      if nargin > 1
        d = nelson.graph_algorithms.internal.degreeOf(d, G.NodeData, G.NodeCount, nodeIDs);
      end
    end
    %-------------------------------------------------------------------------
    function d = outdegree(G, nodeIDs)
      [d, ~] = nelson.graph_algorithms.internal.query('degree', G.NodeCount, G.EndNodesData, [], true);
      if nargin > 1
        d = nelson.graph_algorithms.internal.degreeOf(d, G.NodeData, G.NodeCount, nodeIDs);
      end
    end
    %-------------------------------------------------------------------------
    function nodeIDs = successors(G, nodeID)
      nodeIDs = nelson.graph_algorithms.internal.neighbors(G, nodeID, 'successors', true);
    end
    %-------------------------------------------------------------------------
    function nodeIDs = predecessors(G, nodeID)
      nodeIDs = nelson.graph_algorithms.internal.neighbors(G, nodeID, 'predecessors', true);
    end
    %-------------------------------------------------------------------------
    function [eid, nid] = inedges(G, nodeID)
      [eid, nid] = nelson.graph_algorithms.internal.incidentEdges(G, nodeID, 'in', true);
    end
    %-------------------------------------------------------------------------
    function G = flipedge(G, varargin)
      [G.EndNodesData, G.EdgeData] = nelson.graph_algorithms.internal.flipEdge(G.EndNodesData, G.EdgeData, G.NodeData, G.NodeCount, varargin{:});
    end
    %-------------------------------------------------------------------------
    function varargout = bfsearch(G, s, varargin)
      [T, E] = nelson.graph_algorithms.internal.graphSearch(G, true, false, s, nargout > 1, varargin{:});
      varargout{1} = T;
      if nargout > 1
        varargout{2} = E;
      end
    end
    %-------------------------------------------------------------------------
    function varargout = dfsearch(G, s, varargin)
      [T, E] = nelson.graph_algorithms.internal.graphSearch(G, true, true, s, nargout > 1, varargin{:});
      varargout{1} = T;
      if nargout > 1
        varargout{2} = E;
      end
    end
    %-------------------------------------------------------------------------
    function [P, d, edgepath] = shortestpath(G, s, t, varargin)
      [P, d, edgepath] = nelson.graph_algorithms.internal.shortestPath(G, true, s, t, varargin{:});
    end
    %-------------------------------------------------------------------------
    function [TR, D, E] = shortestpathtree(G, s, varargin)
      [TR, D, E] = nelson.graph_algorithms.internal.shortestPathTreeOf(G, true, s, varargin{:});
    end
    %-------------------------------------------------------------------------
    function d = distances(G, varargin)
      d = nelson.graph_algorithms.internal.distancesMatrix(G, true, varargin{:});
    end
    %-------------------------------------------------------------------------
    function [nodeIDs, dist] = nearest(G, s, d, varargin)
      [nodeIDs, dist] = nelson.graph_algorithms.internal.nearestNodes(G, true, s, d, varargin{:});
    end
    %-------------------------------------------------------------------------
    function [bins, binsizes] = conncomp(G, varargin)
      [bins, binsizes] = nelson.graph_algorithms.internal.connectedComponents(G, true, varargin{:});
    end
    %-------------------------------------------------------------------------
    function tf = hascycles(G)
      EN = G.EndNodesData;
      tf = nelson.graph_algorithms.internal.components('hascycles', G.NodeCount, EN(:, 1), EN(:, 2), true);
    end
    %-------------------------------------------------------------------------
    function [n, H] = toposort(G, varargin)
      opts = nelson.graph_algorithms.internal.nameValueOptions(varargin, struct('Order', 'fast'));
      order = nelson.graph_algorithms.internal.optionChoice(opts.Order, 'Order', {'fast', 'stable'});
      EN = G.EndNodesData;
      n = reshape(nelson.graph_algorithms.internal.components('toposort', G.NodeCount, EN(:, 1), EN(:, 2), true, strcmp(order, 'stable')), 1, []);
      if nargout > 1
        H = reordernodes(G, n);
      end
    end
    %-------------------------------------------------------------------------
    function tf = isdag(G)
      EN = G.EndNodesData;
      tf = nelson.graph_algorithms.internal.components('isdag', G.NodeCount, EN(:, 1), EN(:, 2), true);
    end
    %-------------------------------------------------------------------------
    function H = transclosure(G)
      EN = G.EndNodesData;
      ST = nelson.graph_algorithms.internal.components('transclosure', G.NodeCount, EN(:, 1), EN(:, 2), true);
      H = nelson.graph_algorithms.internal.digraphFromPairs(G, ST(:, 1), ST(:, 2));
    end
    %-------------------------------------------------------------------------
    function H = transreduction(G)
      EN = G.EndNodesData;
      ST = nelson.graph_algorithms.internal.components('transreduction', G.NodeCount, EN(:, 1), EN(:, 2), true);
      H = nelson.graph_algorithms.internal.digraphFromPairs(G, ST(:, 1), ST(:, 2));
    end
    %-------------------------------------------------------------------------
    function [mf, GF, cs, ct] = maxflow(G, s, t, varargin)
      [mf, GF, cs, ct] = nelson.graph_algorithms.internal.maxFlow(G, true, s, t, varargin{:});
    end
    %-------------------------------------------------------------------------
    function C = centrality(G, type, varargin)
      C = nelson.graph_algorithms.internal.centralityOf(G, true, type, varargin{:});
    end
    %-------------------------------------------------------------------------
    function [P, edgeperm] = isomorphism(G1, G2, varargin)
      [P, edgeperm] = nelson.graph_algorithms.internal.isomorphismOf(G1, G2, true, varargin{:});
    end
    %-------------------------------------------------------------------------
    function tf = isisomorphic(G1, G2, varargin)
      if ~strcmp(class(G1), class(G2))
        error('Nelson:graph_algorithms:graphTypeMismatch', _('Both graphs must be of the same type.'));
      end
      if numnodes(G1) ~= numnodes(G2) || numedges(G1) ~= numedges(G2)
        tf = false;
        return
      end
      P = nelson.graph_algorithms.internal.isomorphismOf(G1, G2, true, varargin{:});
      tf = ~isempty(P) || numnodes(G1) == 0;
    end
    %-------------------------------------------------------------------------
    function [paths, edgepaths] = allpaths(G, s, t, varargin)
      [paths, edgepaths] = nelson.graph_algorithms.internal.allPathsOf(G, true, s, t, varargin{:});
    end
    %-------------------------------------------------------------------------
    function [cycles, edgecycles] = allcycles(G, varargin)
      [cycles, edgecycles] = nelson.graph_algorithms.internal.allCyclesOf(G, true, varargin{:});
    end
    %-------------------------------------------------------------------------
    function C = condensation(G)
      EN = G.EndNodesData;
      [bins, ST] = nelson.graph_algorithms.internal.components('condensation', G.NodeCount, EN(:, 1), EN(:, 2), true);
      count = max([0; bins(:)]);
      if isempty(ST)
        ST = zeros(0, 2);
      end
      C = digraph(ST(:, 1), ST(:, 2), [], count);
    end
    %-------------------------------------------------------------------------
    function varargout = plot(G, varargin)
      h = nelson.graph_algorithms.internal.plotGraph(G, true, varargin{:});
      if nargout > 0
        varargout{1} = h;
      end
    end
    %-------------------------------------------------------------------------
    function [nodeCoords, edgeCoords] = layoutcoords(G, varargin)
      method = 'auto';
      opts = varargin;
      if ~isempty(opts)
        method = opts{1};
        opts = opts(2:end);
      end
      [weights, nodeNames] = nelson.graph_algorithms.internal.plotData(G);
      [x, y, z, edgeCoords] = nelson.graph_algorithms.internal.layoutCoords(G.NodeCount, G.EndNodesData, true, weights, nodeNames, method, opts{:});
      nodeCoords = [x, y, z];
    end
  end
  methods (Hidden)
    function nodeIDs = neighbors(G, nodeID)
      error('Nelson:graph_algorithms:directedNeighbors', ...
        _('neighbors is not defined for a directed graph: use successors or predecessors.'));
    end
  end
end
%=============================================================================
